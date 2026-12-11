# Pull box scores by quarter from the NBA stats API (via hoopR): the same PlayerGameLogs endpoint as
# fetch_hoopr_season.R, filtered to one quarter at a time. One row per player per quarter; no overtime.
#
#   data/quarters/quarters_<season>.csv
#
# refresh_live.R runs this for the current season. Past seasons only need it once.
# Usage: Rscript fetch_quarters.R                    every past season that isn't saved yet (about 1 minute each)
#        Rscript fetch_quarters.R 2025-26 2026-27    these seasons, even if already saved

library(hoopR)
library(data.table)

fetch_quarters <- function(season) {
  num <- c("player_id", "min", "pts", "reb", "ast", "stl", "blk", "blka", "tov", "pf", "pfd",
           "ftm", "fta", "fg3m", "fg3a", "plus_minus")
  one_quarter <- function(q) {
    for (try in 1:3) {
      d <- tryCatch(as.data.table(nba_playergamelogs(season = season, season_type = "Regular Season",
                                                     player_id = "", period = q)[[1]]),
                    error = function(e) NULL)
      Sys.sleep(1.5 * try)                          # be polite to stats.nba.com
      if (NROW(d)) break
    }
    if (!NROW(d)) stop("no data for ", season, " quarter ", q)
    setnames(d, tolower(names(d)))
    d <- d[, c("game_id", num), with = FALSE][, (num) := lapply(.SD, as.numeric), .SDcols = num]
    d[, period := q]
  }
  out <- rbindlist(lapply(1:4, one_quarter))        # nothing is saved unless all four quarters arrive
  dir.create("data/quarters", recursive = TRUE, showWarnings = FALSE)
  file <- sprintf("data/quarters/quarters_%s.csv", season)
  fwrite(out, file)
  message(sprintf("%s: %d player-quarters, %d games", file, nrow(out), uniqueN(out$game_id)))
  invisible(out)
}

if (sys.nframe() == 0L) {
  seasons <- commandArgs(trailingOnly = TRUE)
  if (!length(seasons)) {
    source("app/R/scoring.R")
    seasons <- setdiff(sub("^pbp_(.*)\\.csv$", "\\1", list.files("data/pbp", "^pbp_.*\\.csv$")), current_season())
    seasons <- seasons[!file.exists(sprintf("data/quarters/quarters_%s.csv", seasons))]
  }
  for (s in seasons) tryCatch(fetch_quarters(s), error = function(e) message("FAILED ", s, ": ", conditionMessage(e)))
}
