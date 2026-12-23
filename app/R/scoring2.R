# Evil scoring rules and season scoring, lifted from EvilFBB_Exploration.Rmd.
# The "How to Score" page is generated from scoring_rules, so a change here updates the page too.
# After changing a point value, re-run build_history2.R and refresh_live2.R.

library(data.table)

scoring_rules <- fread("
stat,       points, label,                      plural
ej,         15,     Ejection,                   ejections
flag,       10,     Flagrant foul,              flagrant fouls
tech,       10,     Technical foul,             technical fouls
blka,       7.5,    Shot blocked by opponent,   shots blocked
tov,        5,      Turnover,                   turnovers
pf,         3,      Personal foul,              personal fouls
pfd,        3,      Personal foul drawn,        fouls drawn
ftmi,       1,      Missed free throw,          missed free throws
fg3mi,      1,      Missed three-pointer,       missed threes
loss,       1,      Loss,                       losses
gwbb,       -15,    Game-winning buzzer beater, game-winning buzzer beaters
pts,        -1,     Point scored,               points scored
ast,        -0.5,   Assist,                     assists
reb,        -0.5,   Rebound,                    rebounds
stl,        -0.5,   Steal,                      steals
blk,        -0.5,   Block,                      blocks
ftm,        -0.5,   Made free throw,            made free throws
fg3m,       -0.5,   Made three-pointer,         made threes
plus_minus, -0.5,   Each point of plus/minus,   plus/minus
", strip.white = TRUE)
scoring <- setNames(scoring_rules$points, scoring_rules$stat)

# Personal fouls drawn are only tracked from this season on; earlier seasons use free-throw trips,
# which undercounts. Those seasons are shown with an asterisk.
pfd_tracked_from <- "2005-06"
season_lbl <- function(s) paste0(gsub("-", "\u2011", s), ifelse(s < pfd_tracked_from, "*", ""))  # non-breaking hyphen

current_season <- function(today = Sys.Date()) {
  y <- as.integer(format(today, "%Y")) - (as.integer(format(today, "%m")) < 10)
  sprintf("%d-%02d", y, (y + 1) %% 100)
}

box_cols <- c("season_year", "player_id", "player_name", "team_abbreviation", "game_id", "game_date",
              "matchup", "wl", "min", "pts", "reb", "ast", "stl", "blk", "blka", "tov", "pf", "pfd",
              "ftm", "fta", "fg3m", "fg3a", "plus_minus")

read_box <- function(file) {
  d <- fread(file, select = box_cols, encoding = "UTF-8")
  d[, `:=`(game_date = as.Date(game_date), game_id = sprintf("%010d", as.integer(game_id)))]
  d[]
}

tech_types <- c("Technical", "Hanging Technical", "Taunting Technical",
                "Non-Unsportsmanlike Technical", "Double Technical")

# Stats that only the play-by-play has, per player and period (5 and up is overtime)
pbp_stats <- function(season_label) {
  pbp <- fread(sprintf("data/pbp/pbp_%s.csv", season_label),
               colClasses = c(game_id = "character"), encoding = "UTF-8")
  pbp <- pbp[substr(game_id, 3, 3) == "2"]
  fouls <- pbp[action_type == "Foul"]

  ej   <- pbp[action_type == "Ejection", .(ej = .N), by = .(game_id, player_id = person_id, period)]
  flag <- fouls[subtype %like% "^Flagrant Type", .(flag = .N), by = .(game_id, player_id = person_id, period)]

  tech <- fouls[subtype %in% tech_types, .(game_id, player_id = person_id, period)]
  # Second player of each double technical: "Double Technical - Castle, McDaniels (T.Ford)"
  dbl <- fouls[subtype == "Double Technical", .(game_id, team_tri_code, period,
               name2 = trimws(sub("^.*?,\\s*(.*?)\\s*\\(.*$", "\\1", description)))]
  roster <- unique(pbp[person_id > 0 & player_name != "",
                       .(game_id, team_tri_code, player_id = person_id, name2 = player_name)])
  dbl2 <- roster[dbl, on = .(game_id, name2), allow.cartesian = TRUE, nomatch = 0][
    team_tri_code != i.team_tri_code]
  tech <- rbind(tech, dbl2[, .(game_id, player_id, period)])[, .(tech = .N), by = .(game_id, player_id, period)]

  pbp[, secs := as.numeric(sub("^PT(\\d+)M.*", "\\1", clock)) * 60 +
                as.numeric(sub("^PT\\d+M([0-9.]+)S$", "\\1", clock))]
  pbp[, last_period := max(period), by = game_id]
  gw <- pbp[shot_result == "Made" & is_field_goal == 1 & period == last_period & secs == 0]
  gw[, margin_after := fifelse(location == "h", score_home - score_away, score_away - score_home)]
  gwbb <- gw[margin_after > 0 & margin_after - shot_value <= 0,
             .(gwbb = .N), by = .(game_id, player_id = person_id, period)]

  # Free-throw trips = fouls drawn where we know who was fouled (used before pfd was tracked)
  ft <- pbp[action_type == "Free Throw" & subtype != "Free Throw Technical"][order(game_id, action_number)]
  ft[, prev_sub := shift(subtype), by = .(game_id, person_id)]
  ft_trips <- ft[subtype %like% " 1 of \\d$" |
                   (subtype == "Free Throw Clear Path" & !(prev_sub %in% "Free Throw Clear Path")),
                 .(pfd_ft = .N), by = .(game_id, player_id = person_id, period)]

  Reduce(function(a, b) merge(a, b, all = TRUE, by = c("game_id", "player_id", "period")),
         list(ej, flag, tech, gwbb, ft_trips))
}

pbp_cols <- c("ej", "flag", "tech", "gwbb", "pfd_ft")

# Every regular-season player-game of one season, with fantasy points.
# Games without a final result yet (wl is NA) are left out until they finish.
score_season <- function(season_label, box_all, pbp = pbp_stats(season_label)) {
  box <- box_all[season_year == season_label & substr(game_id, 3, 3) == "2" & min > 0 & !is.na(wl)]
  box[, `:=`(ftmi = fta - ftm, fg3mi = fg3a - fg3m, loss = as.integer(wl == 0))]
  per_game <- pbp[, lapply(.SD, sum, na.rm = TRUE), by = .(game_id, player_id), .SDcols = pbp_cols]
  box <- merge(box, per_game, by = c("game_id", "player_id"), all.x = TRUE)
  for (v in pbp_cols) set(box, which(is.na(box[[v]])), v, 0L)
  if (season_label < pfd_tracked_from) box[, pfd := pfd_ft]
  box[, fpts := drop(as.matrix(.SD) %*% scoring), .SDcols = names(scoring)]
  box[, c("fta", "fg3a", "wl", "pfd_ft") := NULL]
  box[]
}

# The same games split into quarters (1 to 4, no overtime), one row per player per quarter, from the
# files fetch_quarters.R saves. `games` is the result of score_season(). A loss belongs to the whole
# game, so it isn't counted in any quarter.
score_quarters <- function(season_label, games, pbp = pbp_stats(season_label)) {
  q <- fread(sprintf("data/quarters/quarters_%s.csv", season_label), colClasses = c(game_id = "character"))
  # all = TRUE: a technical or ejection can come in a quarter the player never checked into
  q <- merge(q, pbp[period <= 4], by = c("game_id", "player_id", "period"), all = TRUE)
  for (v in setdiff(names(q), c("game_id", "player_id", "period"))) set(q, which(is.na(q[[v]])), v, 0L)
  q <- merge(games[, .(game_id, player_id, season_year, player_name, team_abbreviation, game_date, matchup)],
             q, by = c("game_id", "player_id"))
  q[, `:=`(ftmi = fta - ftm, fg3mi = fg3a - fg3m, loss = 0L)]
  if (season_label < pfd_tracked_from) q[, pfd := pfd_ft]
  q[, fpts := drop(as.matrix(.SD) %*% scoring), .SDcols = names(scoring)]
  q[, c("fta", "fg3a", "pfd_ft") := NULL]
  q[]
}

# Totals per player within each group of `by` (e.g. season_year, month); most recent name is kept.
total_by_player <- function(games, by = NULL) {
  games[order(game_date), c(list(player_name = player_name[.N],
                                 team = paste(unique(team_abbreviation), collapse = "/"),
                                 first_season = season_year[1], last_season = season_year[.N],
                                 gp = .N, fpts = sum(fpts)), lapply(.SD, sum)),
        by = c(by, "player_id"), .SDcols = names(scoring)]
}

# Stats with their own records on the History page. Re-run build_history2.R after adding one.
game_record_stats <- c(blka = "Times blocked", tov = "Turnovers", pf = "Fouls", pfd = "Fouls drawn",
                       fg3mi = "Missed threes", ftmi = "Missed free throws")
season_record_stats <- c(game_record_stats, flag = "Flagrant fouls", tech = "Technical fouls",
                         ej = "Ejections")

# The record for each stat, as a list named by stat. If players tie, the one with more Evil points has the
# record. Every time that player reached it is kept, most Evil first.
record_holders <- function(d, stats) {
  sapply(names(stats), function(s) d[get(s) == max(get(s))][order(-fpts)][player_id == player_id[1]],
         simplify = FALSE)
}

# The n stats that added the most points, e.g. "9 turnovers, 6 shots blocked, 1 ejection"
# source_items() gives them as a vector named by stat; top_sources() joins them into one line.
source_items <- function(row, n = 3, good = FALSE) {
  count <- unlist(row[, names(scoring), with = FALSE])
  # good = TRUE gives the stats that took the most points away instead (for the fewest-Evil-points records)
  sign <- if (good) -1 else 1
  top <- head(order(-sign * count * scoring), n)
  top <- top[sign * (count * scoring)[top] > 0]
  one <- ifelse(scoring_rules$stat == "blka", "shot blocked",
                tolower(sub("^Personal foul drawn$", "foul drawn", scoring_rules$label)))
  items <- ifelse(names(scoring)[top] == "plus_minus", paste(sub("-", "\u2212", count[top]), "plus/minus"),
               paste(format(count[top], big.mark = ",", trim = TRUE),
                     ifelse(count[top] == 1, one[top], scoring_rules$plural[top])))
  setNames(items, names(scoring)[top])
}
top_sources <- function(row, n = 3, good = FALSE) {
  paste(gsub(" ", "\u00a0", source_items(row, n, good)), collapse = ", ")   # non-breaking spaces keep each stat on one line
}

# What the Player of the Month, Award Race and All-Evil Team pages need to show a finished season:
# every player's totals (with position), the top of each month, and the top few games, quarters and
# fourth-quarter totals. `positions` is player_id and pos. Built for each season by build_history2.R.
season_archive <- function(games, quarters, positions, keep = 10) {
  totals <- total_by_player(games)
  totals[positions, on = "player_id", pos := i.pos]
  by_month <- total_by_player(copy(games)[, start := as.Date(format(game_date, "%Y-%m-01"))], "start")
  top <- function(d) d[order(-fpts)][seq_len(min(.N, keep))]
  list(totals = totals,
       months = by_month[order(start, -fpts)][, head(.SD, keep), by = start],
       top_games = top(games),
       # each player's Evil-est and least Evil game of the season, for the Players page
       extremes = unique(rbind(games[order(-fpts)][, .SD[1], by = player_id], games[order(fpts)][, .SD[1], by = player_id])),
       top_quarters = top(quarters),
       fourth = top(total_by_player(quarters[period == 4])))
}

# ---- Teams ----------------------------------------------------------------------------------------
# Every abbreviation used since 1996-97 and the franchise it belongs to, following the NBA's own franchise
# histories (the Sonics are the Thunder's, the 1996-2002 Hornets are Charlotte's). franchise is today's abbreviation.
franchises <- fread("
abbr, franchise, team_id,    name
ATL,  ATL,       1610612737, Atlanta Hawks
BOS,  BOS,       1610612738, Boston Celtics
BKN,  BKN,       1610612751, Brooklyn Nets
NJN,  BKN,       1610612751, New Jersey Nets
CHA,  CHA,       1610612766, Charlotte Hornets
CHH,  CHA,       1610612766, Charlotte Hornets
CHI,  CHI,       1610612741, Chicago Bulls
CLE,  CLE,       1610612739, Cleveland Cavaliers
DAL,  DAL,       1610612742, Dallas Mavericks
DEN,  DEN,       1610612743, Denver Nuggets
DET,  DET,       1610612765, Detroit Pistons
GSW,  GSW,       1610612744, Golden State Warriors
HOU,  HOU,       1610612745, Houston Rockets
IND,  IND,       1610612754, Indiana Pacers
LAC,  LAC,       1610612746, LA Clippers
LAL,  LAL,       1610612747, Los Angeles Lakers
MEM,  MEM,       1610612763, Memphis Grizzlies
VAN,  MEM,       1610612763, Vancouver Grizzlies
MIA,  MIA,       1610612748, Miami Heat
MIL,  MIL,       1610612749, Milwaukee Bucks
MIN,  MIN,       1610612750, Minnesota Timberwolves
NOP,  NOP,       1610612740, New Orleans Pelicans
NOH,  NOP,       1610612740, New Orleans Hornets
NOK,  NOP,       1610612740, New Orleans/Oklahoma City Hornets
NYK,  NYK,       1610612752, New York Knicks
OKC,  OKC,       1610612760, Oklahoma City Thunder
SEA,  OKC,       1610612760, Seattle SuperSonics
ORL,  ORL,       1610612753, Orlando Magic
PHI,  PHI,       1610612755, Philadelphia 76ers
PHX,  PHX,       1610612756, Phoenix Suns
POR,  POR,       1610612757, Portland Trail Blazers
SAC,  SAC,       1610612758, Sacramento Kings
SAS,  SAS,       1610612759, San Antonio Spurs
TOR,  TOR,       1610612761, Toronto Raptors
UTA,  UTA,       1610612762, Utah Jazz
WAS,  WAS,       1610612764, Washington Wizards
", strip.white = TRUE)

# Names a team went by under the same abbreviation (first and last season, inclusive)
team_eras <- fread("
abbr, from,    to,      name
WAS,  1996-97, 1996-97, Washington Bullets
CHA,  2004-05, 2013-14, Charlotte Bobcats
LAC,  1996-97, 2014-15, Los Angeles Clippers
", strip.white = TRUE)

# What a team was called in a season, e.g. team_name("SEA", "2005-06") is "Seattle SuperSonics"
team_name <- function(abbr, season) {
  a <- abbr; s <- season
  era <- team_eras[abbr == a & from <= s & to >= s]
  if (nrow(era)) era$name[1] else franchises[abbr == a]$name[1]
}

# Adds the franchise to games, quarters or totals that have team_abbreviation (or team). Changes d in place.
with_franchise <- function(d) {
  col <- if ("team_abbreviation" %in% names(d)) "team_abbreviation" else "team"
  d[franchises, on = setNames("abbr", col), franchise := i.franchise][]
}

team_keep <- 10   # games and quarters kept per franchise; a franchise's top 5 and records only need a few

# The most and fewest Evil games for each franchise, and every game at the franchise record for a counted stat
team_top_games <- function(games) {
  per <- function(o) games[order(o), head(.SD, team_keep), by = franchise]
  stat_max <- rbindlist(lapply(names(game_record_stats), function(s)
    games[, head(.SD[get(s) == max(get(s)) & get(s) > 0][order(-fpts)], team_keep), by = franchise]))   # ties go to more Evil points
  unique(rbind(per(-games$fpts), per(games$fpts), stat_max, use.names = TRUE), by = c("game_id", "player_id"))
}

# What the Teams page needs: every player's totals with each franchise each season (a traded player has a row
# for each team), and the top games, quarters and fourth-quarter totals for each franchise.
# team_merge() joins two of these (e.g. the finished seasons and this one); the result is the same as building
# it from all the games at once.
team_summary <- function(games, quarters, old = NULL) {
  games <- with_franchise(copy(games)); quarters <- with_franchise(copy(quarters))
  seasons <- total_by_player(games, c("season_year", "franchise"))[, `:=`(first_season = season_year, last_season = season_year)]
  team_merge(old, list(seasons = seasons, games = games, quarters = quarters,
                       fourth = total_by_player(quarters[period == 4], c("season_year", "franchise"))))
}
team_merge <- function(a, b) {
  top <- function(d) d[order(-fpts), head(.SD, team_keep), by = franchise]
  list(seasons = rbind(a$seasons, b$seasons, fill = TRUE),
       games = team_top_games(rbind(a$games, b$games, fill = TRUE)),
       quarters = top(rbind(a$quarters, b$quarters, fill = TRUE)),
       fourth = top(rbind(a$fourth, b$fourth, fill = TRUE)))
}
