# Pull a season the Kaggle files don't cover from the NBA stats API (via hoopR) and save it in the same
# layout as the Kaggle data, so the scoring code in EvilFBB_Exploration.Rmd works unchanged.
#
#   data/box/player_boxscores_<season>.csv  (same columns as player_boxscores.csv, for what we use)
#   data/pbp/pbp_<season>.csv               (same columns as the split Kaggle play-by-play)
#
# Play-by-play is cached per game in data/hoopr_cache/<season>/, so re-running only fetches new games.
# Usage: Rscript fetch_hoopr_season.R 2026-27

library(hoopR)
library(data.table)

fetch_hoopr_season <- function(season = "2026-27", season_type = "Regular Season") {
  dir.create("data/box", recursive = TRUE, showWarnings = FALSE)
  dir.create("data/pbp", recursive = TRUE, showWarnings = FALSE)
  cache <- file.path("data/hoopr_cache", season)
  dir.create(cache, recursive = TRUE, showWarnings = FALSE)

  # ---- Box scores: PlayerGameLogs, the same endpoint the Kaggle box scores came from ----
  gl <- as.data.table(nba_playergamelogs(season = season, season_type = season_type,
                                         player_id = "")[[1]])
  setnames(gl, tolower(names(gl)))
  num <- c("player_id", "team_id", "min", "fgm", "fga", "fg3m", "fg3a", "ftm", "fta", "oreb", "dreb",
           "reb", "ast", "tov", "stl", "blk", "blka", "pf", "pfd", "pts", "plus_minus")
  gl[, (num) := lapply(.SD, as.numeric), .SDcols = num]
  gl[, `:=`(game_id = as.integer(game_id),          # Kaggle stores game_id as a number
            game_date = as.Date(substr(game_date, 1, 10)),
            wl = as.integer(wl == "W"))]            # Kaggle: 1 = win, 0 = loss
  box_file <- sprintf("data/box/player_boxscores_%s.csv", season)
  fwrite(gl, box_file)
  message(sprintf("%s: %d player-games, %d games, through %s", box_file, nrow(gl),
                  uniqueN(gl$game_id), max(gl$game_date)))

  # ---- Play-by-play (v3), one game at a time ----
  # One row per game. Kaggle matchup is "AWAY @ HOME": take the home row ("HOME vs. AWAY") and flip
  # it; neutral-site games list both teams as "@", so fall back to the first row.
  games <- gl[, .(game_date = game_date[1],
                  game_matchup = if (any(grepl(" vs\\. ", matchup)))
                    sub("^(\\w+) vs\\. (\\w+)$", "\\2 @ \\1", matchup[grepl(" vs\\. ", matchup)][1])
                  else matchup[1]),
              by = .(game_id = sprintf("%010d", game_id))]
  todo <- games[!file.exists(file.path(cache, paste0(game_id, ".rds")))]
  message(sprintf("Play-by-play: %d games cached, %d to fetch", nrow(games) - nrow(todo), nrow(todo)))
  for (i in seq_len(nrow(todo))) {
    g <- todo$game_id[i]
    pb <- tryCatch(nba_pbp(game_id = g, version = "v3"), error = function(e) NULL)
    if (is.null(pb) || !nrow(pb)) { message("  failed: ", g); next }
    saveRDS(as.data.table(pb), file.path(cache, paste0(g, ".rds")))
    if (i %% 25 == 0) message(sprintf("  %d / %d", i, nrow(todo)))
    Sys.sleep(1)                                    # be polite to stats.nba.com
  }

  pbp <- rbindlist(lapply(list.files(cache, full.names = TRUE), readRDS), fill = TRUE)
  pbp <- merge(pbp, games, by = "game_id")
  out <- pbp[, .(game_id, game_date, game_matchup,
                 team_id = as.integer(team_id), person_id = as.integer(person_id),
                 action_id = as.integer(action_id), action_number = as.integer(action_number),
                 clock, period = as.integer(period), team_tri_code = team_tricode,
                 player_name, player_name_i,
                 xlegacy = as.integer(x_legacy), ylegacy = as.integer(y_legacy),
                 shot_distance = as.integer(shot_distance), shot_result,
                 is_field_goal = as.integer(is_field_goal),
                 score_home = as.integer(fifelse(score_home == "", NA_character_, score_home)),
                 score_away = as.integer(fifelse(score_away == "", NA_character_, score_away)),
                 points_total = as.integer(points_total), location, description, action_type,
                 subtype = sub_type, video_available = as.integer(video_available),
                 shot_value = as.integer(shot_value))]
  setorder(out, game_id, action_number)
  pbp_file <- sprintf("data/pbp/pbp_%s.csv", season)
  fwrite(out, pbp_file)
  message(sprintf("%s: %d rows, %d games", pbp_file, nrow(out), uniqueN(out$game_id)))
  invisible(list(box = gl, pbp = out))
}

# Positions for every player in NBA history (one listed position per career: G, F, C, G-F, F-G,
# F-C, C-F). Saved to data/positions.csv for the All-Evil team.
fetch_positions <- function(season = "2026-27") {
  pi <- as.data.table(nba_playerindex(historical = 1, season = season)[[1]])
  out <- pi[, .(player_id = as.integer(PERSON_ID),
                player_name = paste(PLAYER_FIRST_NAME, PLAYER_LAST_NAME),
                position = POSITION, from_year = FROM_YEAR, to_year = TO_YEAR)]
  dir.create("data", showWarnings = FALSE)
  fwrite(out, "data/positions.csv")
  message(sprintf("data/positions.csv: %d players", nrow(out)))
  invisible(out)
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  season <- if (length(args)) args[1] else "2026-27"
  fetch_hoopr_season(season)
  fetch_positions(season)
}
