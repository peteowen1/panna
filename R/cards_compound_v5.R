#' Exact Betfair Compound NB + Poisson Football Cards Convolution (v5)
#'
#' Computes exact Over/Under probabilities for total Betfair Exchange football
#' cards under Betfair's red-card settlement rules:
#' \deqn{Y_{\text{total}} = Y_{\text{non2y}} + 3 \cdot SY}
#' where \eqn{Y_{\text{non2y}} \sim \mathrm{NegBin}(\mu_{\text{non2y}}, r_{\text{non2y}})}
#' counts normal yellow cards plus straight red cards (1 card each on Betfair),
#' and \eqn{SY \sim \mathrm{Poisson}(\mu_{2y})} independently counts
#' second-yellow dismissals (3 Betfair cards each: 1st yellow + 2nd yellow +
#' red, matching 99.39% of historical Betfair Exchange cards settlements).
#'
#' The exact discrete CDF at any integer threshold \eqn{k \ge 0} is the finite
#' convolution:
#' \deqn{P(Y_{\text{total}} \le k) = \sum_{s=0}^{\lfloor k/3 \rfloor} P(SY = s) \cdot P(Y_{\text{non2y}} \le k - 3s)}
#' which requires zero truncation approximation and guarantees exact
#' monotonicity in `mu_non2y`, `mu_2y`, and `line`.
#'
#' @param mu_non2y Numeric vector of expected non-2nd-yellow cards (`>= 0`).
#' @param r_non2y Numeric vector of Negative Binomial dispersion (`size`)
#'   parameters (`> 0`).
#' @param mu_2y Numeric vector of expected 2nd-yellow dismissals (`>= 0`).
#' @param lines Numeric vector of Over/Under card lines (default `c(2.5, 3.5)`).
#' @param clip_eps Numeric probability clipping margin in `[0, 0.5)` so
#'   probabilities lie strictly in `[clip_eps, 1 - clip_eps]` (default `1e-5`).
#' @return A `data.frame` with `mu_total`, `var_total`, and paired
#'   `p_over_<line>` / `p_under_<line>` columns for every line in `lines`
#'   (e.g. `p_over_2_5`, `p_under_2_5`, `p_over_3_5`, `p_under_3_5`).
#' @export
predict_betfair_cards_compound_probs <- function(mu_non2y,
                                                 r_non2y,
                                                 mu_2y,
                                                 lines = c(2.5, 3.5),
                                                 clip_eps = 1e-5) {
  if (!is.numeric(lines) || length(lines) == 0L || any(!is.finite(lines))) {
    cli::cli_abort("`lines` must be a non-empty finite numeric vector.")
  }
  eps <- as.numeric(clip_eps)
  if (length(eps) != 1L || !is.finite(eps) || eps < 0 || eps >= 0.5) {
    cli::cli_abort("`clip_eps` must be a single finite number in [0, 0.5).")
  }

  mu_v <- as.numeric(mu_non2y)
  r_v <- as.numeric(r_non2y)
  sy_v <- as.numeric(mu_2y)
  n <- max(length(mu_v), length(r_v), length(sy_v))

  fmt_line <- function(x) {
    gsub("\\.", "_", format(x, trim = TRUE, scientific = FALSE))
  }
  line_tags <- vapply(lines, fmt_line, character(1L))
  if (anyDuplicated(line_tags)) {
    cli::cli_abort("`lines` must contain unique values.")
  }

  if (n == 0L) {
    out <- list(mu_total = numeric(0L), var_total = numeric(0L))
    for (tg in line_tags) {
      out[[paste0("p_over_", tg)]] <- numeric(0L)
      out[[paste0("p_under_", tg)]] <- numeric(0L)
    }
    return(as.data.frame(out))
  }

  recycle_vec <- function(v, nm) {
    lv <- length(v)
    if (lv != 1L && lv != n) {
      cli::cli_abort("`{nm}` has length {lv}, expected 1 or {n}.")
    }
    rep_len(v, n)
  }
  mu_v <- recycle_vec(mu_v, "mu_non2y")
  r_v <- recycle_vec(r_v, "r_non2y")
  sy_v <- recycle_vec(sy_v, "mu_2y")

  # Validate finite domain constraints
  if (any(is.finite(mu_v) & mu_v < 0)) {
    cli::cli_abort("`mu_non2y` must be >= 0.")
  }
  if (any(is.finite(r_v) & r_v <= 0)) {
    cli::cli_abort("`r_non2y` must be > 0.")
  }
  if (any(is.finite(sy_v) & sy_v < 0)) {
    cli::cli_abort("`mu_2y` must be >= 0.")
  }

  ok <- is.finite(mu_v) & is.finite(r_v) & is.finite(sy_v)

  # Exact finite discrete convolution CDF P(Y_non2y + 3*SY <= k)
  exact_cdf <- function(k_int, mu_ok, r_ok, sy_ok) {
    if (k_int < 0L) return(rep(0.0, length(mu_ok)))
    max_s <- as.integer(floor(k_int / 3L))
    acc <- numeric(length(mu_ok))
    for (s in 0L:max_s) {
      p_sy <- stats::dpois(s, lambda = sy_ok)
      rem <- k_int - 3L * s
      acc <- acc + p_sy * stats::pnbinom(rem, size = r_ok, mu = mu_ok)
    }
    pmin(1.0, pmax(0.0, acc))
  }

  out <- list(
    mu_total = ifelse(ok, mu_v + 3.0 * sy_v, NA_real_),
    var_total = ifelse(ok, mu_v + (mu_v * mu_v) / r_v + 9.0 * sy_v, NA_real_)
  )

  mu_ok <- mu_v[ok]
  r_ok <- r_v[ok]
  sy_ok <- sy_v[ok]

  for (idx in seq_along(lines)) {
    ln <- lines[idx]
    tg <- line_tags[idx]
    k_le <- as.integer(floor(ln))
    is_int <- abs(ln - round(ln)) < 1e-9

    p_ov <- rep(NA_real_, n)
    p_un <- rep(NA_real_, n)

    if (any(ok)) {
      cdf_le <- exact_cdf(k_le, mu_ok, r_ok, sy_ok)
      ov_val <- pmin(1.0 - eps, pmax(eps, 1.0 - cdf_le))
      if (is_int) {
        cdf_lt <- exact_cdf(k_le - 1L, mu_ok, r_ok, sy_ok)
        un_val <- pmin(1.0 - eps, pmax(eps, cdf_lt))
      } else {
        un_val <- 1.0 - ov_val
      }
      p_ov[ok] <- ov_val
      p_un[ok] <- un_val
    }

    out[[paste0("p_over_", tg)]] <- p_ov
    out[[paste0("p_under_", tg)]] <- p_un
  }

  as.data.frame(out)
}
