#' Transfermarkt Squad Valuation, Transfer Spend & European Injury Bridge
#'
#' Strictly-causal (`<= asof_date`) club squad market value, net transfer spend,
#' and cross-league European injury load builders backed by the open
#' `salimt/football-datasets` Transfermarkt datalake — solving `panna`'s
#' newly-promoted club cold-start prior (`+0.0081` LL gap) and extending
#' structured injury coverage beyond EPL (`fplverse`) to `ESP`, `GER`, `ITA`,
#' `FRA`, `NED`, `POR`, `TUR`, and `SCO`.
#'
#' @name transfermarkt-bridge
NULL

#' Download and cache a Transfermarkt CSV table from `salimt/football-datasets`
#'
#' @param table Table name: one of `"player_market_value"`,
#'   `"player_latest_market_value"`, `"transfer_history"`, `"player_injuries"`,
#'   `"player_profiles"`, `"team_details"`.
#' @param cache_dir Local cache directory (defaults to `tempdir()`).
#' @param force Logical; re-download even if cached (default `FALSE`).
#' @return A `data.table`.
#' @export
fetch_transfermarkt_csv <- function(table = c("player_latest_market_value",
                                              "player_market_value",
                                              "transfer_history",
                                              "player_injuries",
                                              "player_profiles",
                                              "team_details"),
                                    cache_dir = file.path(tempdir(), "transfermarkt_cache"),
                                    force = FALSE) {
  table <- match.arg(table)
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  dest <- file.path(cache_dir, paste0(table, ".csv"))
  is_lfs_ptr <- function(path) {
    if (!file.exists(path) || file.size(path) > 512) return(FALSE)
    first <- tryCatch(readLines(path, n = 1L, warn = FALSE), error = function(e) "")
    length(first) > 0L && grepl("^version https://git-lfs\\.github\\.com/spec/v1", first[1])
  }
  if (!file.exists(dest) || file.size(dest) < 100 || is_lfs_ptr(dest) || isTRUE(force)) {
    url_raw <- sprintf(
      "https://raw.githubusercontent.com/salimt/football-datasets/main/datalake/transfermarkt/%s/%s.csv",
      table, table
    )
    utils::download.file(url_raw, destfile = dest, mode = "wb", quiet = TRUE)
    if (is_lfs_ptr(dest)) {
      url_lfs <- sprintf(
        "https://media.githubusercontent.com/media/salimt/football-datasets/main/datalake/transfermarkt/%s/%s.csv",
        table, table
      )
      utils::download.file(url_lfs, destfile = dest, mode = "wb", quiet = TRUE)
    }
  }
  data.table::fread(dest, showProgress = FALSE)
}

#' Summarise strictly-causal club squad valuation & net transfer spend priors
#'
#' Computes each club's strictly as-of (`<= asof_date`) total squad valuation,
#' top-11 core valuation, and rolling 365-day gross/net transfer spend — ideal
#' cold-start priors for newly promoted or high-turnover clubs.
#'
#' @param valuations Data frame / `data.table` with `club_name` (or `team`),
#'   `player_id`, `date` (valuation date), and `market_value_eur` (numeric).
#' @param transfers Optional data frame / `data.table` with `date`, `from_club`,
#'   `to_club`, and `fee_eur`.
#' @param asof_date Date cutoff; only records with `date <= asof_date` are used.
#' @return A `data.table` keyed by `club_name` with `n_valued_players`,
#'   `squad_val_eur`, `top11_val_eur`, `log_squad_val`, `spend_12m_eur`,
#'   `sales_12m_eur`, and `net_spend_12m_eur`.
#' @export
summarise_transfermarkt_club_priors <- function(valuations,
                                                transfers = NULL,
                                                asof_date = Sys.Date()) {
  asof <- as.Date(asof_date)
  vt <- data.table::copy(data.table::as.data.table(valuations))
  if (nrow(vt) == 0L) return(data.table::data.table())
  if (!"club_name" %in% names(vt) && "team" %in% names(vt)) {
    data.table::setnames(vt, "team", "club_name")
  }
  vt[, date := as.Date(date)]
  vt <- vt[!is.na(date) & date <= asof & is.finite(market_value_eur) & market_value_eur >= 0]
  if (nrow(vt) == 0L) return(data.table::data.table())

  # Latest valuation strictly <= asof_date per player
  data.table::setorderv(vt, c("player_id", "date"))
  latest <- vt[, .SD[.N], by = player_id]

  out <- latest[, .(
    n_valued_players = .N,
    squad_val_eur = sum(market_value_eur),
    top11_val_eur = sum(utils::head(sort(market_value_eur, decreasing = TRUE), 11L)),
    log_squad_val = log1p(sum(market_value_eur) / 1e6)
  ), by = club_name]

  out[, `:=`(spend_12m_eur = 0.0, sales_12m_eur = 0.0, net_spend_12m_eur = 0.0)]

  if (!is.null(transfers) && nrow(transfers) > 0L) {
    tr <- data.table::copy(data.table::as.data.table(transfers))
    tr[, date := as.Date(date)]
    tr <- tr[!is.na(date) & date <= asof & date > (asof - 365L) & is.finite(fee_eur) & fee_eur > 0]
    if (nrow(tr) > 0L) {
      sp <- tr[, .(spend_12m_eur = sum(fee_eur)), by = .(club_name = to_club)]
      sl <- tr[, .(sales_12m_eur = sum(fee_eur)), by = .(club_name = from_club)]
      out[sp, spend_12m_eur := i.spend_12m_eur, on = "club_name"]
      out[sl, sales_12m_eur := i.sales_12m_eur, on = "club_name"]
      out[, net_spend_12m_eur := spend_12m_eur - sales_12m_eur]
    }
  }
  data.table::setorderv(out, "squad_val_eur", order = -1L)
  out[]
}

#' Compute strictly-causal active European injury value load per club
#'
#' Identifies players actively injured on `asof_date` (`from_date <= asof_date`
#' and `end_date >= asof_date` or `is.na(end_date)` within 180 days) and computes
#' each club's injured player count and injured squad market-value share.
#'
#' @param injuries Data frame / `data.table` with `player_id`, `club_name`,
#'   `from_date`, and `end_date`.
#' @param valuations Data frame / `data.table` with `player_id`, `club_name`,
#'   `date`, and `market_value_eur`.
#' @param asof_date Match/prediction date.
#' @return A `data.table` keyed by `club_name` with `n_injured`,
#'   `injured_val_eur`, and `injured_val_share`.
#' @export
compute_transfermarkt_injury_load <- function(injuries, valuations, asof_date = Sys.Date()) {
  asof <- as.Date(asof_date)
  priors <- summarise_transfermarkt_club_priors(valuations, asof_date = asof)
  if (nrow(priors) == 0L) return(data.table::data.table())

  vt <- data.table::copy(data.table::as.data.table(valuations))
  if (!"club_name" %in% names(vt) && "team" %in% names(vt)) {
    data.table::setnames(vt, "team", "club_name")
  }
  vt[, date := as.Date(date)]
  vt <- vt[!is.na(date) & date <= asof & is.finite(market_value_eur)]
  data.table::setorderv(vt, c("player_id", "date"))
  pval <- vt[, .SD[.N], by = player_id][, .(player_id, val_club = club_name, market_value_eur)]

  inj <- data.table::copy(data.table::as.data.table(injuries))
  if (nrow(inj) == 0L) {
    return(priors[, .(club_name, n_injured = 0L, injured_val_eur = 0.0, injured_val_share = 0.0)])
  }
  inj[, `:=`(from_date = as.Date(from_date), end_date = as.Date(end_date))]
  active <- inj[
    !is.na(from_date) & from_date <= asof &
      ((!is.na(end_date) & end_date >= asof) | (is.na(end_date) & from_date >= (asof - 180L)))
  ]
  active <- unique(active, by = "player_id")
  active <- merge(active, pval, by = "player_id", all.x = TRUE)
  if (!"club_name" %in% names(active)) active[, club_name := val_club]
  active[is.na(club_name) | !nzchar(club_name), club_name := val_club]
  active[!is.finite(market_value_eur), market_value_eur := 0.0]

  agg <- active[!is.na(club_name), .(
    n_injured = .N,
    injured_val_eur = sum(market_value_eur)
  ), by = club_name]

  out <- merge(priors[, .(club_name, squad_val_eur)], agg, by = "club_name", all.x = TRUE)
  out[is.na(n_injured), n_injured := 0L]
  out[is.na(injured_val_eur), injured_val_eur := 0.0]
  out[, injured_val_share := data.table::fifelse(squad_val_eur > 0, pmin(1.0, injured_val_eur / squad_val_eur), 0.0)]
  out[, .(club_name, n_injured, injured_val_eur, injured_val_share)][]
}
