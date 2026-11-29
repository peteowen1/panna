# Join game-logs-rebuild.yml part artifacts into the per-season files that
# pack_publish_game_logs.R reads (GL_PACK_DIR): game_logs_<s>.parquet,
# ng_breakdown_<s>.parquet and ng_player_breakdown_<s>.parquet.
# Percentiles are recomputed by the pack script (panna#507), not here.
#
# Usage (from panna/):  Rscript data-raw/epv/join_rebuild_parts.R <artifacts_dir> <pack_dir>
# Exit 1 if any season is missing a part: a partial season must never be packed.
# Usually run by fetch_rebuild_parts.sh.
suppressMessages({library(arrow); library(data.table); devtools::load_all(quiet = TRUE)})
a <- commandArgs(TRUE)
if (length(a) != 2L) stop("usage: join_rebuild_parts.R <artifacts_dir> <pack_dir>")
src <- a[1]; dst <- a[2]
dir.create(dst, recursive = TRUE, showWarnings = FALSE)
fs <- list.files(src, pattern = "__part[0-9]+of[0-9]+\\.(parquet|empty)$", recursive = TRUE, full.names = TRUE)
if (!length(fs)) stop("no part files under ", src)
info <- data.table(f = fs, b = basename(fs))
info[, `:=`(kind = sub("_[0-9]{4}-[0-9]{4}__.*$", "", b),
            season = sub("^.*_([0-9]{4}-[0-9]{4})__.*$", "\\1", b),
            part = as.integer(sub("^.*__part([0-9]+)of.*$", "\\1", b)),
            nparts = as.integer(sub("^.*of([0-9]+)\\..*$", "\\1", b)),
            empty = grepl("\\.empty$", b))]
bad <- character(0)
for (s in sort(unique(info$season))) {
  gl <- info[season == s & kind == "game_logs"]
  np <- unique(gl$nparts)
  got <- sort(unique(gl$part))
  if (length(np) != 1L || !identical(got, seq_len(np))) {
    message(sprintf("%s: game_logs parts %s of %s -- INCOMPLETE, not joined",
                    s, paste(got, collapse = ","), paste(np, collapse = "/")))
    bad <- c(bad, s); next
  }
  # ng_player_breakdown is NOT stacked: each part totals only its own leagues, so a
  # player who played in two parts' leagues would get two partial rows (the pack
  # script's player-totals check refuses that). It is rebuilt from the joined
  # match breakdown with the same function and row groups 10b uses.
  for (k in c("game_logs", "ng_breakdown")) {
    x <- info[season == s & kind == k & !empty]
    if (!nrow(x)) { cat(sprintf("%s %s: no non-empty parts\n", s, k)); next }
    d <- rbindlist(lapply(x$f, function(f) as.data.table(read_parquet(f))), use.names = TRUE, fill = TRUE)
    if (k == "game_logs") {
      nd <- sum(duplicated(d, by = c("match_id", "player_id")))
      if (nd) { message(sprintf("%s game_logs: %d duplicate (match_id, player_id) keys across parts", s, nd)); bad <- c(bad, s) }
    }
    out <- file.path(dst, sprintf("%s_%s.parquet", k, s))
    write_parquet(d, out)
    cat(sprintf("%s %s: %d part file(s), %d rows -> %s\n", s, k, nrow(x), nrow(d), basename(out)))
    if (k == "ng_breakdown") {
      pl <- .ng_breakdown_players(d)
      out_pl <- file.path(dst, sprintf("ng_player_breakdown_%s.parquet", s))
      write_parquet(pl, out_pl, chunk_size = 5000L)
      cat(sprintf("%s ng_player_breakdown: rebuilt from the joined breakdown, %d rows, %d players -> %s\n",
                  s, nrow(pl), uniqueN(pl$player_id), basename(out_pl)))
    }
  }
}
if (length(bad)) { message("FAILED seasons: ", paste(unique(bad), collapse = " ")); quit(status = 1) }
cat(sprintf("joined %d season(s) into %s\n", length(unique(info$season)), dst))
