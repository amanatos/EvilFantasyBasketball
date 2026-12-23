# Fetch new games for the current season and re-score it for the app (app/data/live.rds).
# The app runs this in the background while it is open; it can also be run by hand or on a schedule.
# Usage: Rscript refresh_live2.R            fetch, then score
#        Rscript refresh_live2.R --no-fetch only re-score what is already downloaded

source("app/R/scoring2.R")

# A finished game ends with a closed 4th period or overtime and a winner.
is_finished <- function(p) {
  last <- max(as.integer(p$period))
  home <- suppressWarnings(max(as.integer(p$score_home), na.rm = TRUE))
  away <- suppressWarnings(max(as.integer(p$score_away), na.rm = TRUE))
  last >= 4 && home != away &&
    any(p$action_type == "period" & p$sub_type == "end" & as.integer(p$period) == last)
}

fetch_games <- function(season) {
  source("fetch_hoopr_season.R")
  # fetch_hoopr_season() never re-downloads a cached game, so one saved while still being played
  # would stay half-finished. Drop those so they are fetched again.
  cached <- list.files(file.path("data/hoopr_cache", season), "\\.rds$", full.names = TRUE)
  finished <- vapply(cached, function(f) is_finished(readRDS(f)), logical(1))
  unlink(cached[!finished])
  fetch_hoopr_season(season)
  source("fetch_quarters.R")
}

# Add one finished season to the summary build_history2.R makes, without re-scoring all the others
add_season <- function(history, season, games, quarters, positions) {
  stopifnot(!season %in% history$seasons)
  top <- function(old, new) rbind(old, new, fill = TRUE)[order(-fpts)][1:100]
  season_tot <- total_by_player(games, "season_year")
  records <- function(old, new, stats) record_holders(unique(rbind(rbindlist(old), new, fill = TRUE)), stats)
  career <- rbind(history$career, total_by_player(games))[order(last_season),
    c(list(player_name = player_name[.N], team = paste(unique(unlist(strsplit(team, "/"))), collapse = "/"),
           first_season = first_season[1], last_season = last_season[.N], gp = sum(gp), fpts = sum(fpts)),
      lapply(.SD, sum)), by = player_id, .SDcols = names(scoring)]
  list(top_games = top(history$top_games, games),
       season_tot = top(history$season_tot, season_tot),
       top_quarters = top(history$top_quarters, quarters),
       fourth_tot = top(history$fourth_tot, total_by_player(quarters[period == 4], "season_year")),
       game_records = records(history$game_records, games, game_record_stats),
       season_records = records(history$season_records, season_tot, season_record_stats),
       career = career, teams = team_summary(games, quarters, old = history$teams), seasons = c(history$seasons, season),
       archive = c(history$archive, setNames(list(season_archive(games, quarters, positions)), season)), built = Sys.time())
}

# When a new season starts, put the one that just ended into app/data/history2.rds. Its games are fetched
# one last time first, in case this wasn't run on the final days or the league corrected a stat.
finish_season <- function(season) {
  history <- readRDS("app/data/history2.rds")
  if (season %in% history$seasons) return(invisible())
  message("Adding ", season, " to the history")
  fetch_games(season)
  fetch_quarters(season)
  pbp <- pbp_stats(season)
  games <- score_season(season, read_box(sprintf("data/box/player_boxscores_%s.csv", season)), pbp)
  missing <- setdiff(games$game_id, sub("\\.rds$", "", list.files(file.path("data/hoopr_cache", season))))
  if (length(missing)) stop("no play-by-play for ", length(missing), " games of ", season, "; will try again next time")
  saveRDS(add_season(history, season, games, score_quarters(season, games, pbp),
                      fread("data/positions.csv", encoding = "UTF-8")[position != "", .(player_id, pos = substr(position, 1, 1))]), "app/data/history2.rds.tmp")
  file.rename("app/data/history2.rds.tmp", "app/data/history2.rds")
}

refresh_live <- function(season = current_season(), fetch = TRUE) {
  if (fetch) {
    fetch_games(season)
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
    if (fetch && old$season < season) finish_season(old$season)   # if this fails, the old file stays up
  }

  dir.create("app/data", recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile(tmpdir = "app/data", fileext = ".tmp") # write then rename: the app never sees a partial file
  saveRDS(list(season = season, games = games, quarters = quarters, positions = positions), tmp)
  file.rename(tmp, "app/data/live.rds")
  message(sprintf("app/data/live.rds: %d player-games through %s", nrow(games), max(games$game_date)))
}

if (sys.nframe() == 0L) refresh_live(fetch = !"--no-fetch" %in% commandArgs(trailingOnly = TRUE))
