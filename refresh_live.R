# Fetch new games for the current season and re-score it for the app (app/data/live.rds).
# The app runs this in the background while it is open; it can also be run by hand or on a schedule.
# Usage: Rscript refresh_live.R            fetch, then score
#        Rscript refresh_live.R --no-fetch only re-score what is already downloaded

source("app/R/scoring.R")

# A finished game ends with a closed 4th period or overtime and a winner.
is_finished <- function(p) {
  last <- max(as.integer(p$period))
  home <- suppressWarnings(max(as.integer(p$score_home), na.rm = TRUE))
  away <- suppressWarnings(max(as.integer(p$score_away), na.rm = TRUE))
  last >= 4 && home != away &&
    any(p$action_type == "period" & p$sub_type == "end" & as.integer(p$period) == last)
}

refresh_live <- function(season = current_season(), fetch = TRUE) {
  if (fetch) {
    source("fetch_hoopr_season.R")
    # fetch_hoopr_season() never re-downloads a cached game, so one saved while still being played
    # would stay half-finished. Drop those so they are fetched again.
    cached <- list.files(file.path("data/hoopr_cache", season), "\\.rds$", full.names = TRUE)
    finished <- vapply(cached, function(f) is_finished(readRDS(f)), logical(1))
    unlink(cached[!finished])
    fetch_hoopr_season(season)
    source("fetch_quarters.R")
    tryCatch(fetch_quarters(season), error = function(e) message("Quarters not updated: ", conditionMessage(e)))
  }
  pbp <- pbp_stats(season)
  games <- score_season(season, read_box(sprintf("data/box/player_boxscores_%s.csv", season)), pbp)
  quarters <- score_quarters(season, games, pbp)

  # One position per player: the first one listed (G-F counts as G). A player who isn't in the list
  # yet, such as a new signing, means it is out of date, so fetch it again.
  if (!file.exists("data/positions.csv")) fetch_positions(season)
  read_positions <- function() fread("data/positions.csv", encoding = "UTF-8")[
    position != "", .(player_id, pos = substr(position, 1, 1))]
  positions <- read_positions()
  if (fetch && !all(games$player_id %in% positions$player_id)) {
    tryCatch({ fetch_positions(season); positions <- read_positions() },
             error = function(e) message("Positions not updated: ", conditionMessage(e)))
  }
  positions <- positions[player_id %in% games$player_id]

  # Fewer games than before means a download came back incomplete. Keep the old file.
  if (file.exists("app/data/live.rds")) {
    old <- readRDS("app/data/live.rds")
    if (old$season == season && nrow(games) < nrow(old$games))
      stop("only ", nrow(games), " player-games, but live.rds already has ", nrow(old$games))
  }

  dir.create("app/data", recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile(tmpdir = "app/data", fileext = ".tmp") # write then rename: the app never sees a partial file
  saveRDS(list(season = season, games = games, quarters = quarters, positions = positions), tmp)
  file.rename(tmp, "app/data/live.rds")
  message(sprintf("app/data/live.rds: %d player-games through %s", nrow(games), max(games$game_date)))
}

if (sys.nframe() == 0L) refresh_live(fetch = !"--no-fetch" %in% commandArgs(trailingOnly = TRUE))
