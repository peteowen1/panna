# Compare rebuilt game-log seasons with the copies published on pannadata@blog-latest,
# column by column, before pack_publish_game_logs.R publishes them.
#
# check_game_logs_coverage.R answers "did coverage drop?". This answers "what moved, and
# by how much?": per season, rows and keys on each side, then for every shared numeric
# column the number of player-matches that changed, the median and 99th-percentile size
# of the change, the correlation old vs new, and values that went NA or came back.
# Read it against what the rebuild was FOR: columns you expected to move should move,
# and nothing else should, beyond the drift the queue already explains.
#
# Usage (from panna/):
#   Rscript data-raw/epv/compare_rebuilt_game_logs.R <pack_dir> <published_dir> [season ...]
#     pack_dir       joined files from join_rebuild_parts.R (game_logs_<s>.parquet)
#     published_dir  blog-latest copies, game_logs_<s>.parquet (fetch_rebuild_parts.sh downloads them)
#     season         default: every game_logs_<s>.parquet in pack_dir
# Writes <pack_dir>/compare_summary.csv (one row per season x column).
# Exit 1 when a season has fewer rows than published, or duplicate keys.
suppressMessages({library(arrow); library(data.table)})
a <- commandArgs(TRUE)
if (length(a) < 2L) stop("usage: compare_rebuilt_game_logs.R <pack_dir> <published_dir> [season ...]")
pack <- a[1]; pub <- a[2]
seasons <- if (length(a) > 2L) a[-(1:2)] else
  sub("^game_logs_(.*)\\.parquet$", "\\1", list.files(pack, pattern = "^game_logs_[0-9]{4}-[0-9]{4}\\.parquet$"))
if (!length(seasons)) stop("no seasons to compare in ", pack)
key <- c("match_id", "player_id")
# Columns whose change is a recompute by design, not a model change: piero_percentile
# is recomputed season-wide by the pack script (panna#507).
SKIP <- c("piero_percentile")
rows <- list(); fail <- character(0)
for (s in seasons) {
  fn <- file.path(pack, sprintf("game_logs_%s.parquet", s)); fo <- file.path(pub, sprintf("game_logs_%s.parquet", s))
  if (!file.exists(fo)) { message(s, ": no published copy at ", fo); fail <- c(fail, s); next }
  n <- as.data.table(read_parquet(fn)); o <- as.data.table(read_parquet(fo))
  dn <- sum(duplicated(n, by = key)); do <- sum(duplicated(o, by = key))
  only_new <- nrow(n[!o, on = key]); only_old <- nrow(o[!n, on = key])
  cat(sprintf("\n== %s: rows new %s, published %s | keys only in new %d, only in published %d | dup keys new %d, published %d\n",
              s, format(nrow(n), big.mark = ","), format(nrow(o), big.mark = ","), only_new, only_old, dn, do))
  cn <- setdiff(names(n), names(o)); co <- setdiff(names(o), names(n))
  if (length(cn)) cat("  columns only in new:", paste(cn, collapse = ", "), "\n")
  if (length(co)) cat("  columns only in published:", paste(co, collapse = ", "), "\n")
  if (nrow(n) < nrow(o) || dn > 0 || only_old > 0) fail <- c(fail, s)
  num <- intersect(names(n)[vapply(n, is.numeric, logical(1))], names(o)[vapply(o, is.numeric, logical(1))])
  num <- setdiff(num, c(key, SKIP))
  m <- merge(n[, c(key, num), with = FALSE], o[, c(key, num), with = FALSE], by = key, suffixes = c(".n", ".o"))
  r <- rbindlist(lapply(num, function(cl) {
    x <- m[[paste0(cl, ".n")]]; y <- m[[paste0(cl, ".o")]]; d <- abs(x - y); ch <- !is.na(d) & d > 1e-9
    data.table(season = s, column = cl, matched = nrow(m), changed = sum(ch),
               went_na = sum(is.na(x) & !is.na(y)), came_back = sum(!is.na(x) & is.na(y)),
               med_abs_change = if (any(ch)) signif(median(d[ch]), 3) else 0,
               p99_abs_change = if (any(ch)) signif(quantile(d[ch], 0.99, names = FALSE), 3) else 0,
               sd_published = signif(sd(y, na.rm = TRUE), 3),
               cor = if (sum(!is.na(x) & !is.na(y)) > 2 && sd(x, na.rm = TRUE) > 0 && sd(y, na.rm = TRUE) > 0)
                 round(cor(x, y, use = "complete.obs"), 5) else NA_real_)
  }))
  moved <- r[changed > 0 | went_na > 0 | came_back > 0][order(-changed)]
  cat(sprintf("  %d of %d numeric columns moved (changed = player-matches with |new - published| > 1e-9; cor near 1 = same ordering):\n",
              nrow(moved), nrow(r)))
  if (nrow(moved)) print(moved[, !c("season", "matched")], nrows = 200, class = FALSE, row.names = FALSE)
  rows[[s]] <- r
  rm(n, o, m); invisible(gc())
}
out <- file.path(pack, "compare_summary.csv")
fwrite(rbindlist(rows), out)
cat(sprintf("\nwrote %s\n", out))
if (length(fail)) { message("FAILED (fewer rows than published, a published player-match missing, duplicate keys or no published copy): ",
                            paste(unique(fail), collapse = " ")); quit(status = 1) }
