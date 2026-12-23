# Score every completed season once and save the small summary the app needs (app/data/history2.rds).
# Run once, then again only when a point value changes. Takes a few minutes. When a new season starts,
# refresh_live2.R adds the finished one by itself.
# Usage: Rscript build_history2.R     (from the project folder; needs the data/pbp files the Rmd creates
#        and the data/quarters files: run fetch_quarters.R first)

source("app/R/scoring2.R")

extra <- list.files("data/box", pattern = "^player_boxscores_.*\\.csv$", full.names = TRUE)
box_all <- rbindlist(lapply(c("player_boxscores.csv", extra), read_box), use.names = TRUE)
seasons <- setdiff(sort(unique(box_all$season_year)), current_season())
# One position per player (the first one listed, so G-F counts as G), the same as refresh_live2.R uses
positions <- fread("data/positions.csv", encoding = "UTF-8")[position != "", .(player_id, pos = substr(position, 1, 1))]

scored <- lapply(seasons, function(s) {
  message(s)
  pbp <- pbp_stats(s)
  games <- score_season(s, box_all, pbp)
  quarters <- score_quarters(s, games, pbp)
  list(games = games, archive = season_archive(games, quarters, positions),
       teams = team_summary(games, quarters),   # quarters are too big to keep, so each season's team summary is made now
       top_quarters = quarters[order(-fpts)][1:100],
       fourth_tot = total_by_player(quarters[period == 4], "season_year"))
})
archive <- setNames(lapply(scored, `[[`, "archive"), seasons)   # one entry per season, for the year dropdowns
games <- rbindlist(lapply(scored, `[[`, "games"))
top_quarters <- rbindlist(lapply(scored, `[[`, "top_quarters"))
fourth_tot <- rbindlist(lapply(scored, `[[`, "fourth_tot"))
teams <- Reduce(team_merge, lapply(scored, `[[`, "teams"))

season_tot <- total_by_player(games, "season_year")

dir.create("app/data", recursive = TRUE, showWarnings = FALSE)
saveRDS(list(top_games = games[order(-fpts)][1:100],
             season_tot = season_tot[order(-fpts)][1:100],
             top_quarters = top_quarters[order(-fpts)][1:100],
             fourth_tot = fourth_tot[order(-fpts)][1:100],   # fourth-quarter points only
             game_records = record_holders(games, game_record_stats),
             season_records = record_holders(season_tot, season_record_stats),
             career = total_by_player(games),
             teams = teams,   # for the Teams page
             seasons = seasons,
             archive = archive,
             built = Sys.time()),
        "app/data/history2.rds")
message(sprintf("app/data/history2.rds: %d player-games, %s to %s",
                nrow(games), min(seasons), max(seasons)))
