# Evil Fantasy Basketball
# Run from RStudio with "Run App", or: Rscript -e "shiny::runApp('app', launch.browser = TRUE)"
#
# Data:  data/live.rds     current season, rebuilt by ../refresh_live2.R. The published site downloads newer
#                          copies from the live-data branch on GitHub, which ../publish_live.R updates.
#        data/history2.rds  completed seasons, built once by ../build_history2.R. ../refresh_live2.R adds each new one.
# Text:  about.md          the About page
# Rules: R/scoring2.R      point values and the Teams page helpers. Shiny loads every file in R/, so R/scoring.R
#                          loads too, but scoring2.R comes after it and has everything it has, so its versions win.

library(shiny)
library(bslib)

refresh_minutes <- 30   # while the app is open, look for new games this often

# Completed seasons: the copy that came with the downloaded scores, unless this app's own was built later
get_history <- function(live) {
  own <- readRDS("data/history2.rds"); sent <- live$history
  built <- function(h) if (is.null(h$built)) 0 else as.numeric(h$built)
  if (!is.null(sent) && built(sent) >= built(own)) sent else own
}

# ---- Live data ---------------------------------------------------------------------------------

# The published site doesn't have the raw data, so it downloads finished scores instead of fetching games.
hosted <- !dir.exists("../data/pbp")
live_url <- "https://raw.githubusercontent.com/amanatos/EvilFantasyBasketball/live-data/live.rds"
live_file <- "data/live.rds"
if (hosted) {
  live_file <- tempfile("live_", fileext = ".rds")
  file.copy("data/live.rds", live_file)   # shown until a newer one arrives
}

# Replace live_file with the copy on GitHub, at most every 10 minutes. If the download fails, is older, or
# doesn't have the columns this version of the app needs, the current scores stay up.
last_download <- as.POSIXct(0)
download_live <- function() {
  if (difftime(Sys.time(), last_download, units = "mins") < 10) return(invisible())
  last_download <<- Sys.time()
  old_timeout <- options(timeout = 15); on.exit(options(old_timeout))
  tmp <- tempfile(tmpdir = dirname(live_file)); on.exit(unlink(tmp), add = TRUE)
  tryCatch({
    download.file(live_url, tmp, mode = "wb", quiet = TRUE)
    new <- readRDS(tmp); old <- readRDS(live_file)
    stopifnot("missing data" = all(names(old) %in% names(new)),
              "missing columns" = all(names(old$games) %in% names(new$games)),
              "older than what is showing" = max(new$games$game_date) >= max(old$games$game_date))
    file.rename(tmp, live_file)
  }, error = function(e) message("Scores not downloaded: ", conditionMessage(e)),
  warning = function(w) message("Scores not downloaded: ", conditionMessage(w)))
  invisible()
}
if (hosted) download_live()

SEASON <- readRDS(live_file)$season   # shown behind the title

# The Rscript to fetch with. The fetch needs hoopR, and each R version has its own project library, so
# if this R (e.g. the one RStudio uses) lacks hoopR, use the newest installed R that has it.
fetch_rscript <- function(root) {
  this_r <- file.path(R.home("bin"), "Rscript")
  if (nzchar(system.file(package = "hoopR"))) return(this_r)
  homes <- Sys.glob(file.path(dirname(R.home()), "R-[0-9]*"))
  versions <- numeric_version(sub("^R-", "", basename(homes)), strict = FALSE)
  for (i in order(versions, decreasing = TRUE, na.last = NA)) {
    lib <- paste0("R-", versions[i][, 1:2])
    found <- Sys.glob(file.path(root, "renv/library", c("", "*"), lib, "*", "hoopR", "DESCRIPTION"))
    if (length(found)) return(file.path(homes[i], "bin", "Rscript"))
  }
  this_r
}

# Start refresh_live2.R in the background if it hasn't been tried in the last `refresh_minutes`.
# Only on the computer that has the raw data; the published site downloads scores instead.
maybe_refresh <- function() {
  if (hosted) return(download_live())
  root <- normalizePath("..")
  log <- file.path(normalizePath("data"), "refresh.log")
  if (file.exists(log) && difftime(Sys.time(), file.mtime(log), units = "mins") < refresh_minutes)
    return(invisible())
  cat("", file = log)
  old <- setwd(root); on.exit(setwd(old))
  rscript <- fetch_rscript(root)
  # Don't pass this R's own paths on to what may be a different version
  env <- Sys.getenv(); env <- env[grepl("^(R_HOME|R_LIBS.*|R_(DOC|SHARE|INCLUDE)_DIR|R_ARCH|RENV_.*)$", names(env))]
  if (length(env)) {
    Sys.unsetenv(names(env))
    on.exit(do.call(Sys.setenv, as.list(env)), add = TRUE)
  }
  system2(rscript, "refresh_live2.R", wait = FALSE, stdout = log, stderr = log)
}

# ---- Leaderboards ------------------------------------------------------------------------------

# Top n by Evil points. Ties share a rank, and everyone tied for the last spot is kept.
top_n <- function(d, n = 5) {
  d <- d[order(-fpts)][, rank := frank(-fpts, ties.method = "min")]
  d[rank <= n]
}

# Top n by a counted stat. Ties go to the player with more Evil points, as in the Rmd.
top_stat <- function(d, stat, n = 5) {
  d <- d[get(stat) > 0][order(-get(stat), -fpts)]
  head(d[, rank := seq_len(.N)], n)
}

# The fewest Evil points (the good guys), with ties sharing a rank like top_n(). Empty in, empty out.
bottom_n <- function(d, n = 5) {
  if (!nrow(d)) return(data.table(fpts = numeric(), rank = integer()))
  d <- d[order(fpts)][, rank := frank(fpts, ties.method = "min")]
  d[rank <= n]
}

# Seasons only count for the fewest-points awards if the player played at least half the games of whoever played the most
qualified <- function(totals) totals[gp >= 0.5 * max(gp)]

# The two "fewest Evil points" awards. Change a name here and it changes everywhere.
low_game_award   <- "Halo Award"
low_season_award <- "Tryhard Award"

# All-Evil team 1, 2 or 3: the next two guards, next two forwards and next center by Evil points.
# Ties go to the player who needed fewer games.
all_evil_team <- function(totals, team) {
  pick <- function(p, ranks) totals[pos == p][order(-fpts, gp)][ranks][!is.na(player_id)]
  pair <- c(2 * team - 1, 2 * team)
  rbind(pick("G", pair)[, spot := paste0("g", seq_len(.N))],
        pick("F", pair)[, spot := paste0("f", seq_len(.N))],
        pick("C", team)[, spot := rep("c", .N)])
}

# The counted-stat awards on the Award Race page (name = stat). Keep in step with the stat_award() lines there.
stat_awards <- c("Swat Magnet" = "blka", "Kris Kringle Award" = "tov", "Bricklayer Award" = "fg3mi",
                 "Hack-a-Shaq Award" = "ftmi", "Early Shower" = "ej", "Bad Noodle Award" = "flag",
                 "NBA\u2019s Biggest Donor" = "tech", "Hacker Award" = "pf", "Teacher\u2019s Pet" = "pfd")

# Everyone who won something in each finished season: one row per player per award per season.
# Uses the archive, so it only needs to be as good as the Player of the Month, Award Race and All-Evil Teams pages.
award_winners <- function(archive) {
  rbindlist(lapply(names(archive), function(s) {
    a <- archive[[s]]; t <- a$totals
    # tb is what breaks a tie in wins: the player's total of this column over the seasons they won
    pick <- function(d, award, tb = "fpts", detail = "") {
      if (nrow(d)) data.table(player_id = d$player_id, player_name = d$player_name, season = s, award = award,
                              detail = detail, tb = d[[tb]])
    }
    one <- function(award, d) pick(top_n(d, 1), award)
    # fewest points wins; a bigger tb is better, so negate
    bottom <- function(award, d) { x <- bottom_n(d, 1); x[, neg := -fpts]; pick(x, award, tb = "neg") }
    rbindlist(c(
      list(one("Most Villainous Player", t), one("Performance of the Year", a$top_games),
           one("Anti-Klay Award", a$top_quarters), one("Dark Lord of the Fourth", a$fourth),
           bottom(low_game_award, a$extremes), bottom(low_season_award, qualified(t))),
      # Counted stats are broken by the total of the stat; ejections, flagrants and technicals are rare, so Evil points
      lapply(names(stat_awards), function(n) {
        stat <- stat_awards[[n]]
        pick(top_stat(t, stat, 1), n, tb = if (stat %in% c("ej", "flag", "tech")) "fpts" else stat)
      }),
      lapply(unique(a$months$start), function(m) pick(top_n(a$months[start == m], 1), "Player of the Month")),
      lapply(1:3, function(k) pick(all_evil_team(t, k), "All-Evil Selections", "fpts", c("First", "Second", "Third")[k]))))
  }))
}

# The 5 players with the most wins of one award. Ties go to the larger total of the tiebreak column (see award_winners).
award_leaders <- function(winners, award_name, top = 5) {
  d <- winners[award == award_name,
               .(n = .N, tb = sum(tb), seasons = list(unique(season)), player_name = player_name[.N],
                 detail = if (award_name == "All-Evil Selections")
                   paste(sprintf("%d\u00a0%s", c(sum(detail == "First"), sum(detail == "Second"), sum(detail == "Third")),
                                 c("First Team", "Second Team", "Third Team")), collapse = ", ") else ""),
               by = player_id]
  head(d[order(-n, -tb, player_name)][, rank := seq_len(.N)], top)
}

# "2004-05, 2006-07" for a few seasons, "7 seasons, 1998-99 to 2010-11" for more
seasons_won <- function(s) {
  if (length(s) <= 3) paste(season_lbl(s), collapse = ", ")
  else paste0(length(s), "\u00a0seasons, ", season_lbl(min(s)), " to ", season_lbl(max(s)))
}

# ---- Hall of Fame ----------------------------------------------------------------------------------
# Ways in: win Most Villainous Player, reach hof_points All-Evil points (First Team 3, Second 2, Third 1),
# or be voted in by the fans. Nobody gets in until they retire. Retirements and fan votes are entered by hand
# in data/hall_of_fame.csv (player_id, player_name, retired = last season, fan_vote = year voted in, finalist = any text to add
# a retired player to the fan-vote finalists by hand; blank otherwise).
hof_points <- 15      # All-Evil points that earn a bid
hof_close  <- 8       # "getting close" for the on-track list
hof_finalist_pts <- 10  # retired players with this many All-Evil points are fan-vote finalists automatically
hof_finalist_n   <- 10  # finalists per year

hof_table <- function(winners) {
  mvp <- winners[award == "Most Villainous Player", .(mvps = .N), by = player_id]
  ae <- winners[award == "All-Evil Selections"]
  ae <- ae[, .(pts = sum(c(First = 3, Second = 2, Third = 1)[detail]), first = sum(detail == "First"),
               second = sum(detail == "Second"), third = sum(detail == "Third")), by = player_id]
  nm <- winners[, .(player_name = player_name[.N]), by = player_id]
  d <- merge(merge(nm, mvp, by = "player_id", all.x = TRUE), ae, by = "player_id", all.x = TRUE)
  for (col in c("mvps", "pts", "first", "second", "third")) set(d, which(is.na(d[[col]])), col, 0)
  d[, qualifies := mvps > 0 | pts >= hof_points]
  d[]
}

# data/hall_of_fame_settings.csv: set show_finalists to "yes" to show the Fan Vote Finalists on the page.
hof_show_finalists <- function(file = "data/hall_of_fame_settings.csv") {
  if (!file.exists(file)) return(FALSE)
  s <- fread(file, colClasses = "character")
  isTRUE(tolower(trimws(s[setting == "show_finalists", value][1])) %in% c("yes", "true", "1"))
}

# data/league_champions.csv (season, name, note): league winners, added by hand. The section stays hidden while it is empty.
hof_champions <- function(file = "data/league_champions.csv") {
  if (!file.exists(file)) return(data.table(season = character(), name = character(), note = character()))
  fread(file, colClasses = "character", encoding = "UTF-8", fill = TRUE)[!is.na(name) & nzchar(name)][order(season, decreasing = TRUE)]
}

hof_entries <- function(file = "data/hall_of_fame.csv") {
  if (!file.exists(file)) return(data.table(player_id = integer(), player_name = character(), retired = character(), fan_vote = character(), finalist = character()))
  e <- fread(file, colClasses = list(character = c("retired", "fan_vote", "finalist")), encoding = "UTF-8")
  if (!"finalist" %in% names(e)) e[, finalist := ""]
  e[, `:=`(retired = trimws(retired), fan_vote = trimws(fan_vote), finalist = trimws(finalist))]
  e[]
}

# Everyone in the Hall of Fame (retired, and in by MVP, All-Evil points or fan vote), plus the table of every player with retirement and
# fan-vote columns filled in. method says how they got in; year is the season they retired (or the fan-vote year).
hof_inductees <- function(winners, e) {
  d <- hof_table(winners)
  d <- merge(d, e[, .(player_id, retired, fan_vote)], by = "player_id", all.x = TRUE)
  d[, is_retired := !is.na(retired) & nzchar(retired)]
  d[, fan := !is.na(fan_vote) & nzchar(fan_vote)]
  inducted <- d[is_retired & (qualifies | fan)]
  # induction year: the season they retired, or the year the fans voted them in
  inducted[, year := ifelse(fan & !qualifies, fan_vote, retired)]
  inducted <- inducted[order(-year, -mvps, -pts)]
  # fan-voted players may have no archive wins at all, so add them from the file
  missing <- e[nzchar(fan_vote) & nzchar(retired) & !player_id %in% inducted$player_id]
  if (nrow(missing)) inducted <- rbind(inducted, data.table(player_id = missing$player_id, player_name = missing$player_name,
                                                            mvps = 0, pts = 0, first = 0, second = 0, third = 0, qualifies = FALSE, retired = missing$retired,
                                                            fan_vote = missing$fan_vote, is_retired = TRUE, fan = TRUE, year = missing$fan_vote), fill = TRUE)
  inducted[, method := ifelse(mvps > 0, "Auto-bid (MVP)", ifelse(pts >= hof_points, "Auto-bid (All-Evil Teams)", "Fan Vote"))]
  list(d = d, inducted = inducted)
}

# One Hall of Fame row: [photo] [name + why] [season] with the numbers underneath
# With a method ("Auto-bid (MVP)" etc.) the line under the name says how they got in, and the numbers go underneath.
hof_row <- function(r, score, method = NULL) {
  stats <- c(if (r$mvps > 0) sprintf("%d\u00a0MVP%s", r$mvps, if (r$mvps > 1) "s" else ""),
             if (r$pts > 0) sprintf("%s All-Evil points", r$pts))
  why <- c(stats, if (!is.na(r$fan_vote) && nzchar(r$fan_vote)) "Fan vote")
  counts <- sprintf("%d First, %d Second, %d Third Team", r$first, r$second, r$third)
  tags$li(div(class = "lb-row",
              div(class = "lb-body", headshot(r$player_id),
                  name_block(r$player_name, if (is.null(method)) paste(why, collapse = " \u00b7 ") else method, r$player_id),
                  div(class = "lb-score", score))),
          div(class = "lb-sources", if (is.null(method)) counts else paste(c(stats, counts), collapse = " \u00b7 ")))
}

# Order awards are listed in on a player's page
award_order <- c("Most Villainous Player", "Performance of the Year", "Anti-Klay Award", "Dark Lord of the Fourth",
                 low_season_award, low_game_award, names(stat_awards), "Player of the Month", "All-Evil Selections")

# "Player of the Month" stays as is; an All-Evil selection is named for its team
award_label <- function(award, detail) ifelse(award == "All-Evil Selections", paste0("All-Evil ", detail, " Team"), award)

month_table <- function(season) {
  y <- as.integer(substr(season, 1, 4))
  data.table(start = as.Date(sprintf("%d-%02d-01", c(y, y, y, rep(y + 1L, 4)), c(10:12, 1:4))))
}

all_time <- function(live) {
  history <- get_history(live)
  done <- live$season %in% history$seasons
  new <- if (done) live$games[0] else live$games
  new_quarters <- if (done) live$quarters[0] else live$quarters
  career <- rbind(history$career, total_by_player(new))
  career <- career[order(last_season), c(list(player_name = player_name[.N],
                                              first_season = min(first_season), last_season = max(last_season),
                                              gp = sum(gp), fpts = sum(fpts)), lapply(.SD, sum)),
                   by = player_id, .SDcols = names(scoring)]
  new_seasons <- total_by_player(new, "season_year")
  # Fewest points: every player's best game of each finished season, and each finished season's qualifying totals
  extremes <- if (length(history$archive)) rbindlist(lapply(history$archive, `[[`, "extremes"), fill = TRUE) else new[0]
  all_seasons <- if (length(history$archive))
    rbindlist(lapply(names(history$archive), function(s) cbind(season_year = s, qualified(history$archive[[s]]$totals))), fill = TRUE)
  with_new <- function(old, d, stats) record_holders(unique(rbind(rbindlist(old), d, fill = TRUE)), stats)
  list(games = top_n(rbind(history$top_games, new, fill = TRUE)),
       seasons = top_n(rbind(history$season_tot, new_seasons)),
       career = top_n(career),
       quarter = top_n(rbind(history$top_quarters, new_quarters, fill = TRUE), 1),
       fourth = top_n(rbind(history$fourth_tot, total_by_player(new_quarters[period == 4], "season_year")), 1),
       low_game = bottom_n(rbind(extremes, new, fill = TRUE), 1),
       low_season = if (is.null(all_seasons)) bottom_n(new_seasons[0], 1) else bottom_n(all_seasons, 1),
       game_records = with_new(history$game_records, new, game_record_stats),
       season_records = with_new(history$season_records, new_seasons, season_record_stats))
}

# The same records as the History page, counting only games played for franchise f (see team_summary in R/scoring2.R)
franchise_records <- function(td, f) {
  s <- td$seasons[franchise == f]
  g <- td$games[franchise == f]
  career <- s[order(last_season), c(list(player_name = player_name[.N], first_season = min(first_season),
                                         last_season = max(last_season), gp = sum(gp), fpts = sum(fpts)), lapply(.SD, sum)),
              by = player_id, .SDcols = names(scoring)]
  # Fewest points needs half the games of whoever played the most that season, the same bar as the league record
  most <- td$seasons[, .(most = max(gp)), by = season_year]
  qual <- s[most, on = "season_year", nomatch = 0][gp >= 0.5 * most]
  # A stat nobody on the team has ever had (say, an ejection) has no record
  holders <- function(d, stats) { r <- record_holders(d, stats); r[vapply(names(r), function(x) r[[x]][[x]][1] > 0, TRUE)] }
  list(games = top_n(g), seasons = top_n(s), career = top_n(career),
       quarter = top_n(td$quarters[franchise == f], 1), fourth = top_n(td$fourth[franchise == f], 1),
       low_game = bottom_n(g, 1), low_season = bottom_n(qual, 1),
       game_records = holders(g, game_record_stats), season_records = holders(s, season_record_stats))
}

# ---- Gold for all-time records ---------------------------------------------------------------------
# Wherever an all-time record (a #1 on the History page) shows up on the site, its row is marked is_record and drawn in gold.
# A row is the record when it is the same game (or quarter), or the same player's same season with the same games and total.
# So a traded player's part of a season with one team can't match a full-season record, and franchise-only records don't count.
game_key    <- c("game_id", "player_id")
quarter_key <- c("game_id", "player_id", "period")
season_key  <- c("player_id", "season_year", "gp", "fpts")
career_key  <- c("player_id", "gp", "fpts")
row_keys <- function(d, cols) if (nrow(d)) do.call(paste, c(lapply(cols, function(c) d[[c]]), sep = "|")) else character()

# kind: games, seasons, career, quarter, fourth, low_game, low_season, or "game:<stat>" / "season:<stat>" for a counted stat.
# at is all_time()'s result.
mark_record <- function(d, kind, at) {
  rec <- switch(kind, games = at$games, seasons = at$seasons, career = at$career, quarter = at$quarter, fourth = at$fourth,
                low_game = at$low_game, low_season = at$low_season,
                if (startsWith(kind, "game:")) at$game_records[[sub("^game:", "", kind)]] else at$season_records[[sub("^season:", "", kind)]])
  if (!is.null(rec) && "rank" %in% names(rec)) rec <- rec[rank == 1]
  key <- if (kind %in% c("games", "low_game") || startsWith(kind, "game:")) game_key else
    switch(kind, quarter = quarter_key, career = career_key, season_key)
  ok <- !is.null(rec) && nrow(rec) > 0 && all(key %in% names(d))
  d <- copy(d)
  d[, is_record := if (ok) row_keys(d, key) %in% row_keys(rec, key) else FALSE][]
}

# The same, for everything records_view() shows (History, and one franchise on the Teams page)
mark_all_time <- function(r, at) {
  for (k in c("games", "seasons", "career", "quarter", "fourth", "low_game", "low_season")) r[[k]] <- mark_record(r[[k]], k, at)
  r$game_records   <- sapply(names(r$game_records), function(s) mark_record(r$game_records[[s]], paste0("game:", s), at), simplify = FALSE)
  r$season_records <- sapply(names(r$season_records), function(s) mark_record(r$season_records[[s]], paste0("season:", s), at), simplify = FALSE)
  r
}

# "Los Angeles Lakers" -> "Lakers", for the script under a team's cards
team_nickname <- function(name) if (grepl("Trail Blazers$", name)) "Trail Blazers" else sub(".* ", "", name)

# ---- Display helpers ---------------------------------------------------------------------------

pts_fmt  <- function(x) format(x, big.mark = ",", nsmall = 1, trim = TRUE)
date_fmt <- function(d) paste0(format(d, "%b "), as.integer(format(d, "%d")), format(d, ", %Y"))
games_fmt <- function(n) paste0(format(n, big.mark = ","), "\u00a0", ifelse(n == 1, "game", "games"))

game_meta   <- function(r) paste0(r$matchup, ", ", date_fmt(r$game_date))
season_meta <- function(r) paste0(r$team, ", ", games_fmt(r$gp))
quarter_meta <- function(r) paste0(c("1st", "2nd", "3rd", "4th")[r$period], "\u00a0quarter, ", game_meta(r))
fourth_meta  <- function(r) paste0(r$team, ", ", r$gp, "\u00a0fourth\u00a0", ifelse(r$gp == 1, "quarter", "quarters"))

# Blackletter title with a script season under it (or "All-Time")
brand <- function(size, tag = div, script = SEASON) {
  tag(class = paste0("brand-lockup brand-", size),
      span(class = "brand-text", "Evil Fantasy Basketball"), " ",
      span(class = "brand-year", script))
}

# Seasons that can be picked on the Player of the Month, Award Race and All-Evil Teams pages: this one,
# then each finished season in the history, newest first.
past_seasons <- rev(names(get_history(readRDS(live_file))$archive))
season_picker <- function(id) {
  if (!length(past_seasons)) return(NULL)
  div(class = "season-picker",
      tags$label(`for` = id, "Season"),
      selectInput(id, NULL, choices = c(SEASON, setdiff(past_seasons, SEASON)), selected = SEASON, selectize = FALSE))
}

# Official NBA photo, looked up by player id. If there isn't one, the plain silhouette behind it shows.
headshot <- function(player_id = NULL) {
  div(class = "headshot",
      if (!is.null(player_id))
        img(src = sprintf("https://cdn.nba.com/headshots/nba/latest/260x190/%d.png", as.integer(player_id)),
            alt = "", onerror = "this.remove()"))
}

# "Shareef Abdur-Rahim" -> small "Shareef", big "Abdur-Rahim"
# With a player id, the name is a link to that player's page (see the click handler in the page header)
name_block <- function(name, meta, id = NULL) {
  first <- if (grepl(" ", name)) sub(" .*", "", name) else ""
  who <- tagList(span(class = "lb-first", first), " ", span(class = "lb-last", sub("^\\S+ ", "", name)))
  div(class = "lb-name",
      if (is.null(id)) who else tags$a(class = "player-link", href = "#", `data-player` = as.integer(id), who),
      span(class = "lb-meta", meta))
}

# Ranked rows: [rank] [score] [name] [photo], with a line of detail underneath.
# By default the score is Evil points and the detail is what earned them.
leader_list <- function(d, meta, score = function(r) pts_fmt(r$fpts), detail = top_sources) {
  if (!nrow(d)) return(p(class = "lb-empty", "Nobody yet."))
  tags$ol(class = "lb", lapply(seq_len(nrow(d)), function(i) {
    r <- d[i]
    tags$li(class = if (isTRUE(r$is_record)) "is-record",
            div(class = "lb-row",
                div(class = "lb-rank", r$rank),
                div(class = "lb-body",
                    div(class = "lb-score", score(r)),
                    name_block(r$player_name, meta(r), r$player_id),
                    headshot(r$player_id))),
            div(class = "lb-sources", detail(r)))
  }))
}

# One Player of the Month row: [photo] [name] [score] [month]
month_row <- function(month, winner = NULL, leading = FALSE) {
  month_box <- div(class = "month-box", format(month, "%b"))
  if (is.null(winner)) {
    return(tags$li(class = "month-future",
                   div(class = "lb-row",
                       div(class = "lb-body", headshot(), name_block("??????? ???????", "No games yet")),
                       month_box)))
  }
  tags$li(class = if (leading) "month-leading",
          div(class = "lb-row",
              div(class = "lb-body",
                  headshot(winner$player_id),
                  name_block(winner$player_name, season_meta(winner), winner$player_id),
                  div(class = "lb-score", pts_fmt(winner$fpts))),
              month_box),
          div(class = "lb-sources",
              if (leading) span(class = "tag", "Leading now"), top_sources(winner)))
}

# Reigning Player of the Month, shown at the bottom of every page
reigning_banner <- function(month, winners) {
  div(class = "reigning",
      div(class = "reigning-label", "Reigning Player of the Month"),
      tags$ul(class = "lb", lapply(seq_len(nrow(winners)), function(i) month_row(month, winners[i]))))
}

# Small rows for the History records and the awards: [count] [name] [photo], with the details underneath
small_rows <- function(d, value, meta, detail, class = NULL) {
  tags$ul(class = "lb", lapply(seq_len(nrow(d)), function(i) {
    r <- d[i]
    tags$li(class = if (isTRUE(r$is_record)) "is-record",
            div(class = "lb-row",
                div(class = paste(c("lb-rank record-count", class), collapse = " "), value(r)),
                div(class = "lb-body", name_block(r$player_name, NULL, r$player_id), headshot(r$player_id))),
            div(class = "lb-sources", div(class = "record-when", meta(r)), detail(r)))
  }))
}

# One record, with the stat as a heading
record_tile <- function(title, d, ...) {
  div(class = "record", h3(class = "record-stat", title), small_rows(d, ...))
}

# One record per stat.
# A player who reached it more than once gets a single row.
record_list <- function(records, meta) {
  lapply(names(records), function(s) {
    d <- copy(records[[s]])[, times := .N, by = player_id]
    if ("is_record" %in% names(d)) d[, is_record := any(is_record), by = player_id]
    d <- unique(d, by = "player_id")
    record_tile(
      tagList(season_record_stats[[s]],
              if (s == "pfd") span(class = "record-since", paste("since", season_lbl(pfd_tracked_from)))),
      d, value = function(r) r[[s]], meta = meta,
      detail = function(r) paste0(pts_fmt(r$fpts), " Evil points",
                                  if (r$times > 1) sprintf(". Did it %d times; this one was the most Evil.", r$times)))
  })
}

# A record for Evil points themselves, with what earned the points underneath
points_record <- function(title, d, meta) {
  record_tile(title, d, value = function(r) pts_fmt(r$fpts), meta = meta, detail = top_sources, class = "record-points")
}

# Just the leader, with the rest of the top 5 behind a dropdown. `rows` draws them: leader_list or small_rows.
award_list <- function(d, ..., rows = leader_list) {
  rest <- d[rank > 1]
  tagList(
    rows(d[rank == 1], ...),
    if (nrow(rest)) tags$details(class = "more",
                                 tags$summary(span(class = "when-closed", "Show top 5"), span(class = "when-open", "Hide top 5")),
                                 rows(rest, ...)))
}

evil_card <- function(title, ..., class = NULL, note = NULL, script = SEASON) {
  tags$section(class = paste(c("award-card", class), collapse = " "),
               div(class = "award-head", brand("sm", script = script), h2(class = "award-name", title),
                   if (!is.null(note)) p(class = "award-note", note)),
               ...)
}

# One small award: its name, what it is for, the leader and the top 5 dropdown
award_tile <- function(award, note, d, ...) {
  div(class = "record",
      h3(class = "record-stat", award),
      p(class = "record-note", note),
      if (nrow(d)) award_list(d, ..., rows = small_rows) else p(class = "lb-sources", "Nobody yet."))
}

# Small award for Evil points themselves, with what earned them underneath
points_award <- function(award, note, d, meta) {
  award_tile(award, note, d, value = function(r) pts_fmt(r$fpts), meta = meta, detail = top_sources, class = "record-points")
}

# Small award for the fewest Evil points, with the stats that took the most points away underneath
low_points_award <- function(award, note, d, meta) {
  award_tile(award, note, d, value = function(r) pts_fmt(r$fpts), meta = meta,
             detail = function(r) top_sources(r, good = TRUE), class = "record-points")
}

# Small award for the most of one counted stat, with Evil points underneath
stat_award <- function(award, stat, what, totals, at = NULL) {
  d <- top_stat(totals, stat)
  if (!is.null(at)) d <- mark_record(d, paste0("season:", stat), at)   # gold if it is the all-time record
  award_tile(award, paste("Most", what), d, value = function(r) r[[stat]], meta = season_meta,
             detail = function(r) paste(pts_fmt(r$fpts), "Evil points"))
}

# Halfcourt to NBA dimensions, basket at the top. 10 units = 1 foot.
court_lines <- HTML('
<svg class="court-lines" viewBox="0 0 500 470" aria-hidden="true">
  <rect class="paint" x="170" y="0" width="160" height="190"/>
  <path d="M190 0V190M310 0V190"/>
  <circle cx="250" cy="190" r="60"/>
  <path d="M30 0V142A237.5 237.5 0 0 0 470 142V0"/>
  <path d="M210 40V52.5A40 40 0 0 0 290 52.5V40"/>
  <path d="M190 470A60 60 0 0 1 310 470"/>
  <path class="rim" d="M220 40H280"/>
  <circle class="rim" cx="250" cy="52.5" r="7.5"/>
</svg>')

# Five players in their spots on the court; where each spot is lives in style.css (.spot-g1 and so on)
lineup <- function(team) {
  div(class = "court", court_lines,
      tags$ul(class = "lineup", lapply(seq_len(nrow(team)), function(i) {
        r <- team[i]
        tags$li(class = paste0("spot spot-", r$spot, if (isTRUE(r$is_record)) " is-record"),
                div(class = "spot-photo", headshot(r$player_id)),
                div(class = "spot-plate",
                    name_block(r$player_name, paste0(c(G = "Guard", F = "Forward", C = "Center")[[r$pos]], ", ", r$team), r$player_id),
                    div(class = "lb-score", pts_fmt(r$fpts))))
      })))
}

# Social media buttons at the bottom of the About page
socials <- list(
  list(label = "YouTube",   icon = "youtube",   url = "https://www.youtube.com/@AndSometimesYlytics"),
  list(label = "Instagram", icon = "instagram", url = "https://www.instagram.com/andsometimes.y/"),
  list(label = "TikTok",    icon = "tiktok",    url = "https://www.tiktok.com/@andsometimes.y"),
  list(label = "X",         icon = "x-twitter", url = "https://x.com/ands0metimesy"),
  list(label = "Bluesky",   icon = "bluesky",   url = "https://bsky.app/profile/andsometimes-y.bsky.social")
)
social_links <- function() {
  div(class = "socials",
      h3(class = "socials-label", "Follow along"),
      div(class = "socials-row", lapply(socials, function(s) {
        tags$a(class = "social-btn", href = s$url, target = "_blank", rel = "noopener noreferrer",
               icon(s$icon), s$label)
      })))
}

rule_card <- function(title, d) {
  tags$section(class = "score-card",
               h3(class = "score-cat", title),
               lapply(seq_len(nrow(d)), function(i) div(class = "score-row",
                                                        span(d$label[i]),
                                                        span(class = if (d$points[i] > 0) "score-pts score-evil" else "score-pts score-good",
                                                             sub("-", "\u2212", sprintf("%+g", d$points[i]))))))
}

# The records cards on the History page, and on the Teams page for one franchise.
# r is what all_time() or franchise_records() gives; script goes under each card's title.
records_view <- function(r, script = "All-Time") {
  # Seasons before fouls drawn were tracked get an asterisk
  game <- function(x) paste0(game_meta(x), if (x$season_year < pfd_tracked_from) "*")
  season <- function(x) paste0(season_lbl(x$season_year), ", ", season_meta(x))
  quarter <- function(x) paste0(quarter_meta(x), if (x$season_year < pfd_tracked_from) "*")
  fourth <- function(x) paste0(season_lbl(x$season_year), ", ", fourth_meta(x))
  career <- function(x) paste0(season_lbl(x$first_season), " to ", season_lbl(x$last_season), ", ", games_fmt(x$gp))
  tagList(
    div(class = "award-grid award-race",
        evil_card("Single Games", script = script, award_list(r$games, game)),
        evil_card("Single Seasons", script = script, award_list(r$seasons, season)),
        evil_card("Points Leaders", script = script, award_list(r$career, career))),
    div(class = "award-grid",
        evil_card("Single-Game Records", script = script,
                  div(class = "record-grid",
                      points_record("Evil points in a quarter", r$quarter, quarter),
                      record_tile("Fewest Evil points in a game", r$low_game, value = function(r) pts_fmt(r$fpts), meta = game,
                                  detail = function(r) top_sources(r, good = TRUE), class = "record-points"),
                      record_list(r$game_records, game))),
        evil_card("Single-Season Records", script = script,
                  div(class = "record-grid",
                      points_record("Fourth-quarter Evil points", r$fourth, fourth),
                      record_tile("Fewest Evil points in a season", r$low_season, value = function(r) pts_fmt(r$fpts), meta = season,
                                  detail = function(r) top_sources(r, good = TRUE), class = "record-points"),
                      record_list(r$season_records, season)))))
}

# A number with a label under it (Players and Teams pages); gold if it is a record
stat_tile <- function(label, value, sub = NULL, gold = FALSE) {
  div(class = paste("stat-tile", if (gold) "gold"), div(class = "stat-value", value),
      div(class = "stat-label", label), if (!is.null(sub)) div(class = "stat-sub", sub))
}

# Team picker: today's 30 franchises, by name
franchise_choices <- local({
  f <- franchises[abbr == franchise][order(name)]
  c("Pick a team" = "", setNames(f$franchise, f$name))
})

# ---- Page ----------------------------------------------------------------------------------------

ui <- page_navbar(
  title = span(class = "nav-brand", "Evil Fantasy Basketball"),
  window_title = paste("Evil Fantasy Basketball", SEASON),
  id = "section",
  fillable = FALSE,
  theme = bs_theme(version = 5, bg = "#060d22", fg = "#f2e8d5", primary = "#e8701f"),
  header = tagList(
    tags$head(
      tags$script(HTML("
        // A player name anywhere on the site opens that player on the Players page
        document.addEventListener('click', function(e) {
          var a = e.target.closest('.player-link');
          if (!a) return;
          e.preventDefault();
          Shiny.setInputValue('go_player', a.dataset.player, {priority: 'event'});
        });
        // Hall of Famers get a small HOF tag after their name wherever it links to their page
        var hofIds = {};
        function tagHof() {
          document.querySelectorAll('.player-link').forEach(function(a) {
            if (a.closest('.hof-list')) return;
            var last = a.querySelector('.lb-last');
            if (!last) return;
            var has = last.querySelector('.hof-tag');
            if (hofIds[a.dataset.player]) {
              if (!has) { var t = document.createElement('span'); t.className = 'hof-tag'; t.title = 'Hall of Famer'; t.textContent = 'HOF'; last.insertBefore(t, last.querySelector('.team-tag')); }
            } else if (has) { has.remove(); }
          });
        }
        // Each franchise's all-time Evil points leader (franchise points only) gets that team's logo after their name.
        // If the logo can't load, the team's abbreviation shows instead.
        var leaders = {};
        function teamTag(t) {
          var s = document.createElement('span'); s.className = 'team-tag';
          s.title = 'All-time Evil points leader, ' + t.name;
          var img = document.createElement('img'); img.alt = t.abbr;
          img.src = 'https://cdn.nba.com/logos/nba/' + t.team_id + '/primary/L/logo.svg';
          img.onerror = function() { s.textContent = t.abbr; s.classList.add('team-tag-text'); };
          s.appendChild(img);
          return s;
        }
        function tagLeaders() {
          document.querySelectorAll('.player-link').forEach(function(a) {
            var last = a.querySelector('.lb-last');
            if (!last) return;
            var teams = leaders[a.dataset.player] || [];
            var want = teams.map(function(t) { return t.abbr; }).join(',');
            if ((last.dataset.leads || '') === want) return;   // already right; also stops the observer looping
            last.querySelectorAll('.team-tag').forEach(function(t) { t.remove(); });
            last.dataset.leads = want;
            teams.forEach(function(t) { last.appendChild(teamTag(t)); });
          });
        }
        function tagAll() { tagHof(); tagLeaders(); }
        var hofTimer = null;
        new MutationObserver(function() { clearTimeout(hofTimer); hofTimer = setTimeout(tagAll, 60); })
          .observe(document.documentElement, {childList: true, subtree: true});
        $(document).on('shiny:connected', function() {
          Shiny.addCustomMessageHandler('hof_ids', function(ids) {
            hofIds = {}; [].concat(ids).forEach(function(i) { hofIds[i] = true; }); tagHof();
          });
          Shiny.addCustomMessageHandler('franchise_leaders', function(list) {
            leaders = {};
            [].concat(list).forEach(function(t) { (leaders[t.id] = leaders[t.id] || []).push(t); });
            tagLeaders();
          });
          Shiny.setInputValue('hof_ready', Math.random());
          Shiny.addCustomMessageHandler('show_player', function(m) {
            setTimeout(function() { var c = document.querySelector('.player-card'); if (c) c.scrollIntoView(); }, 150);
          });
        });")),
      tags$link(rel = "stylesheet", href = paste0(
        "https://fonts.googleapis.com/css2?family=Grenze+Gotisch:wght@700;800&family=Great+Vibes",
        "&family=Oswald:wght@400;500;600&family=Libre+Baskerville:ital,wght@0,400;0,700;1,400&display=swap")),
      tags$link(rel = "stylesheet", href = paste0("style.css?v=", as.integer(file.mtime("www/style.css"))))),
    div(class = "hero",
        brand("lg", h1),
        img(class = "hero-ball", src = "efb_logo1.png", alt = "Evil Fantasy Basketball logo"),
        div(class = "hero-tagline", "May the worst team win."),
        div(class = "hero-updated", textOutput("updated", inline = TRUE)))),
  footer = uiOutput("reigning"),
  
  nav_panel("About",
            evil_card("About", class = "text-card",
                      div(class = "prose", markdown(readLines("about.md", encoding = "UTF-8", warn = FALSE))),
                      social_links())),
  
  nav_panel("How to Score",
            evil_card("How to Score", class = "text-card",
                      div(class = "score-grid",
                          rule_card("Earns points", scoring_rules[points > 0]),
                          rule_card("Costs points", scoring_rules[points < 0])),
                      div(class = "prose",
                          h3(class = "prose-head", "Other things to note:"),
                          tags$ul(
                            tags$li("This only tracks the regular season."),
                            tags$li("You have to play to get credit for a loss."),
                            tags$li("Plus/minus can be negative or positive! A -20 counts as 10 evil points"),
                            tags$li("Defensive 3 seconds, delay of game, or any team Technicals don't count as Technicals"),
                            tags$li("If you're wondering why there's no missed two-pointers, that's because I forgot. I just don't want to change the scoring mid-season"),
                            tags$li("A game-winning buzzer beater only counts if the clock is literally at 0.0 when the shot goes in."))))),
  
  nav_panel("Players",
            evil_card("Players", class = "player-card", script = "All-Time",
                      note = "Search any player since 1996\u201197 for their Evil points and awards",
                      div(class = "player-search",
                          selectizeInput("player", NULL, choices = NULL, width = "100%",
                                         options = list(placeholder = "Search for a player...", maxOptions = 50,
                                                        onInitialize = I('function() { this.setValue(""); }')))),
                      uiOutput("player_page"))),
  
  nav_panel("Teams",
            evil_card("Teams", class = "team-card", script = textOutput("teams_year", inline = TRUE),
                      note = "Every NBA franchise since 1996\u201197. Players only count for the games they played there.",
                      div(class = "season-picker team-pickers",
                          div(class = "picker", tags$label(`for` = "team_pick", "Team"),
                              selectInput("team_pick", NULL, choices = franchise_choices, selectize = FALSE)),
                          conditionalPanel("input.franchise_view == 'Roster'", class = "picker",
                                           tags$label(`for` = "franchise_season", "Season"),
                                           selectInput("franchise_season", NULL, choices = SEASON, selectize = FALSE))),
                      navset_pill(id = "franchise_view", nav_panel("Roster"), nav_panel("Franchise Records")),
                      uiOutput("team_head")),
            uiOutput("team_page")),
  
  nav_panel("Player of the Month",
            evil_card("Player of the Month", class = "month-card", script = textOutput("months_year", inline = TRUE), note = "Most points in each calendar month",
                      season_picker("months_season"), uiOutput("months"))),
  
  nav_panel("Award Race", season_picker("awards_season"), uiOutput("awards")),
  
  nav_panel("All-Evil Teams",
            evil_card("All-Evil Teams", class = "team-card", script = textOutput("team_year", inline = TRUE), note = "The team you DON'T want to see your favorite player on",
                      season_picker("team_season"),
                      navset_pill(id = "team",
                                  nav_panel("First Team", uiOutput("team1")),
                                  nav_panel("Second Team", uiOutput("team2")),
                                  nav_panel("Third Team", uiOutput("team3")))),
            p(class = "history-note",
              "Players listed at two positions are put at their primary position.")),
  
  nav_panel("Accolades", uiOutput("accolades")),
  
  nav_panel("History",
            uiOutput("records"),
            p(class = "history-note", paste0(
              "Regular season records since 1996\u201197. * Fouls drawn weren't fully tracked before ",
              season_lbl(pfd_tracked_from), ". For those seasons, only fouls where a player shoots free throws could be found, so scores ",
              "run low. We're working to capture the rest."))
  ),
  
  nav_panel("Hall of Fame", uiOutput("hall"))
)

# ---- Server --------------------------------------------------------------------------------------

server <- function(input, output, session) {
  observe({ invalidateLater(60 * 1000); maybe_refresh() })
  
  # Re-read when the contents of live.rds change, so open pages update on their own. Comparing contents
  # rather than the file time means a refresh with no new games doesn't close an open dropdown.
  live <- reactivePoll(5000, session, function() tools::md5sum(live_file),
                       function() readRDS(live_file))
  
  output$updated <- renderText(paste("Through games of", date_fmt(max(live()$games$game_date))))
  
  month_totals <- reactive({
    games <- copy(live()$games)[, start := as.Date(format(game_date, "%Y-%m-01"))]
    total_by_player(games, "start")
  })
  
  # The winner of the latest month that is over. Nobody reigns until the season's first month ends.
  output$reigning <- renderUI({
    over <- month_totals()[start < as.Date(format(Sys.Date(), "%Y-%m-01"))]
    if (nrow(over)) reigning_banner(max(over$start), top_n(over[start == max(start)], 1))
  })
  
  # The script season in the Player of the Month and All-Evil Teams card titles follows the picker
  output$months_year <- renderText(if (is.null(input$months_season)) SEASON else input$months_season)
  output$team_year   <- renderText(if (is.null(input$team_season)) SEASON else input$team_season)
  
  # Everything the three season pages show, for the season picked: this one from the live scores, a finished
  # one from the history archive (already cut down to the top of each list, which is all the pages use).
  season_view <- function(season) {
    lv <- live()
    if (is.null(season) || season == lv$season) {
      totals <- total_by_player(lv$games)[, season_year := lv$season]
      totals[lv$positions, on = "player_id", pos := i.pos]
      return(list(season = lv$season, current = TRUE, totals = totals, games = lv$games, quarters = lv$quarters,
                  low_games = lv$games[order(fpts)][, .SD[1], by = player_id],
                  fourth = total_by_player(lv$quarters[period == 4])[, season_year := lv$season], months = month_totals()))
    }
    a <- get_history(lv)$archive[[season]]
    req(a)
    # season_year lets the season totals be matched with the all-time records (copies, so the archive isn't changed)
    list(season = season, current = FALSE, totals = copy(a$totals)[, season_year := season], games = a$top_games,
         quarters = a$top_quarters, low_games = a$extremes, fourth = copy(a$fourth)[, season_year := season], months = a$months)
  }
  
  output$months <- renderUI({
    v <- season_view(input$months_season)
    totals <- v$months
    this_month <- as.Date(format(Sys.Date(), "%Y-%m-01"))
    # A finished season shows the months that were played (some seasons ran into summer or started late)
    starts <- if (v$current) month_table(v$season)$start else sort(unique(totals$start))
    tags$ol(class = "lb", lapply(as.list(starts), function(m) {
      top <- totals[start == m]
      if (!nrow(top)) return(month_row(m))
      top <- top_n(top, 1)   # more than one row only if players tie
      lapply(seq_len(nrow(top)), function(i) month_row(m, top[i], leading = v$current && m == this_month))
    }))
  })
  
  # To add an award, add a line to one of the two small-award cards
  output$awards <- renderUI({
    v <- season_view(input$awards_season)
    games <- v$games; totals <- v$totals; quarters <- v$quarters
    at <- records_all()
    gold <- function(d, kind) mark_record(d, kind, at)   # all-time records show in gold
    tagList(
      div(class = "award-grid award-race",
          evil_card("Most Villainous Player", note = "Most Evil points", script = v$season,
                    award_list(gold(top_n(totals), "seasons"), season_meta)),
          evil_card("Performance of the Year", note = "Most Evil points in one game", script = v$season,
                    award_list(gold(top_n(games), "games"), game_meta))),
      div(class = "award-grid award-race",
          evil_card("Stat Leaders", script = v$season, div(class = "record-grid",
                                                           points_award("Anti-Klay Award", "Most Evil points in one quarter", gold(top_n(quarters), "quarter"), quarter_meta),
                                                           points_award("Dark Lord of the Fourth", "Most fourth-quarter Evil points",
                                                                        gold(top_n(v$fourth), "fourth"), fourth_meta),
                                                           low_points_award(low_game_award, "Fewest Evil points in one game", gold(bottom_n(v$low_games), "low_game"), game_meta),
                                                           low_points_award(low_season_award, "Fewest Evil points in a season, with at least half the games",
                                                                            gold(bottom_n(qualified(totals)), "low_season"), season_meta),
                                                           stat_award("Swat Magnet", "blka", "times blocked", totals, at),
                                                           stat_award("Kris Kringle Award", "tov", "turnovers", totals, at),
                                                           stat_award("Bricklayer Award", "fg3mi", "missed threes", totals, at),
                                                           stat_award("Hack-a-Shaq Award", "ftmi", "missed free throws", totals, at))),
          evil_card("Foul Trouble", script = v$season, div(class = "record-grid",
                                                           stat_award("Early Shower", "ej", "ejections", totals, at),
                                                           stat_award("Bad Noodle Award", "flag", "flagrant fouls", totals, at),
                                                           stat_award("NBA\u2019s Biggest Donor", "tech", "technical fouls", totals, at),
                                                           stat_award("Hacker Award", "pf", "fouls", totals, at),
                                                           stat_award("Teacher\u2019s Pet", "pfd", "fouls drawn", totals, at)))),
      p(class = "history-note",
        "Overtime and losses don\u2019t count toward quarters. ",
        "When players tie on a counted stat, the tiebreaker is Evil points. ",
        if (v$season < pfd_tracked_from)
          paste0("* Fouls drawn weren\u2019t fully tracked before ", season_lbl(pfd_tracked_from),
                 ", so Evil points and Teacher\u2019s Pet run low this season.")))
  })
  
  # Positions are each player's primary position in the NBA's player list, not one per season
  team_view <- reactive(season_view(input$team_season))
  # A player whose season is the all-time Evil points record shows in gold
  all_evil_lineup <- function(k) lineup(mark_record(all_evil_team(team_view()$totals, k), "seasons", records_all()))
  output$team1 <- renderUI(all_evil_lineup(1))
  output$team2 <- renderUI(all_evil_lineup(2))
  output$team3 <- renderUI(all_evil_lineup(3))
  
  output$records <- renderUI(records_view(mark_all_time(records_all(), records_all())))
  
  records_all <- reactive(all_time(live()))
  
  # Every award ever won, from the finished seasons
  winners <- reactive({
    archive <- get_history(live())$archive
    if (length(archive)) award_winners(archive) else data.table(player_id = integer(), player_name = character(),
                                                                season = character(), award = character(), detail = character(), tb = numeric())
  })
  
  # ---- Players page: one row per player per season, finished seasons from the archive plus this one ----
  player_seasons <- reactive({
    lv <- live(); archive <- get_history(lv)$archive
    d <- rbindlist(lapply(names(archive), function(s) cbind(season = s, archive[[s]]$totals)), fill = TRUE)
    if (!lv$season %in% names(archive)) d <- rbind(d, cbind(season = lv$season, total_by_player(lv$games)), fill = TRUE)
    d[, season_rank := frank(-fpts, ties.method = "min"), by = season]
    d[]
  })
  
  # Search list: every player, biggest villains first. Server-side, so the page doesn't carry thousands of names.
  player_choices <- reactive({
    p <- player_seasons()[order(season), .(name = player_name[.N], first = season[1], last = season[.N], f = sum(fpts)),
                          by = player_id][order(-f)]
    setNames(p$player_id, sprintf("%s (%s to %s)", p$name, p$first, p$last))
  })
  observe({
    updateSelectizeInput(session, "player", server = TRUE, selected = isolate(input$player), choices = player_choices())
  })
  
  # Hall of Famers, for the HOF tags and the Players page. Re-read every minute so edits to the CSV show up.
  hof_info <- reactive({
    invalidateLater(60 * 1000)
    w <- winners()
    if (!nrow(w)) return(data.table(player_id = integer()))
    hof_inductees(w, hof_entries())$inducted
  })
  observe({
    req(input$hof_ready)
    session$sendCustomMessage("hof_ids", as.list(as.integer(hof_info()$player_id)))
  })
  
  # Each franchise's all-time Evil points leader, counting only points scored for that franchise (the same as
  # the top of Points Leaders on its Teams page). Players who tie both count.
  franchise_leaders <- reactive({
    td <- team_data()
    if (is.null(td)) return(data.table(player_id = integer(), franchise = character(), team_id = integer(), name = character()))
    tot <- td$seasons[, .(fpts = sum(fpts)), by = .(franchise, player_id)]
    lead <- tot[tot[, .I[fpts == max(fpts)], by = franchise]$V1]
    lead[franchises[abbr == franchise], on = "franchise", `:=`(team_id = i.team_id, name = i.name)]
    lead[order(name)]
  })
  observe({
    req(input$hof_ready)
    l <- franchise_leaders()
    session$sendCustomMessage("franchise_leaders", lapply(seq_len(nrow(l)), function(i)
      list(id = as.integer(l$player_id[i]), abbr = l$franchise[i], team_id = as.character(l$team_id[i]), name = l$name[i])))
  })
  
  # A name clicked on another page: open that player
  observeEvent(input$go_player, {
    updateSelectizeInput(session, "player", server = TRUE, selected = input$go_player, choices = player_choices())
    nav_select("section", "Players")
    session$sendCustomMessage("show_player", TRUE)
  })
  
  output$player_page <- renderUI({
    req(input$player)
    id <- as.numeric(input$player)
    d <- player_seasons()[player_id == id][order(season)]
    req(nrow(d))
    w <- winners()[player_id == id]
    w[, label := award_label(award, detail)]
    by_season <- if (!nrow(w)) w[0] else w[, .(awards = paste(sprintf("%s%s", names(table(label)), ifelse(table(label) > 1, paste0(" \u00d7", table(label)), "")),
                                                              collapse = ", ")), by = season]
    d[, awards := NA_character_]
    if (nrow(by_season)) d[by_season, on = "season", awards := i.awards]
    in_progress <- d$season == live()$season & !d$season %in% names(get_history(live())$archive)
    best <- d[which.max(fpts)]
    # Evil-est and least Evil single games: finished seasons from the archive, this one from the live games
    lv <- live(); archive <- get_history(lv)$archive
    ex <- rbindlist(lapply(archive, function(a) a$extremes[player_id == id]), fill = TRUE)
    if (!lv$season %in% names(archive)) ex <- rbind(ex, lv$games[player_id == id], fill = TRUE)
    hi <- ex[which.max(fpts)]; lo <- ex[which.min(fpts)]
    # Records: anything this player holds on the History page is shown in gold
    rec <- records_all()
    career_rec <- nrow(rec$career[rank == 1 & player_id == id]) > 0
    best_rec  <- function(season) nrow(rec$seasons[rank == 1 & player_id == id & season_year == season]) > 0
    hi_rec <- nrow(rec$games[rank == 1 & player_id == id & game_id == hi$game_id]) > 0
    lo_rec <- nrow(rec$low_game[rank == 1 & player_id == id & game_id == lo$game_id]) > 0
    low_season_rec <- function(season) nrow(rec$low_season[rank == 1 & player_id == id & season_year == season]) > 0
    stat_rec <- function(s, season) s %in% names(season_record_stats) &&
      nrow(rec$season_records[[s]][player_id == id & season_year == season]) > 0
    tile <- stat_tile
    # The biggest sources of a season's points, each in gold if it is the record for that stat
    sources <- function(row) {
      items <- source_items(row)
      # built as one string so no stray spaces appear before the commas
      HTML(paste(vapply(seq_along(items), function(k) {
        text <- htmltools::htmlEscape(gsub(" ", "\u00a0", items[[k]]))
        if (stat_rec(names(items)[k], row$season)) paste0('<span class="gold-text">', text, "</span>") else text
      }, ""), collapse = ", "))
    }
    
    won <- if (!nrow(w)) w[0] else w[, .(n = .N, seasons = list(unique(season)),
                                         teams = if (award[1] == "All-Evil Selections") paste(sprintf("%d\u00a0%s", c(sum(detail == "First"), sum(detail == "Second"), sum(detail == "Third")),
                                                                                                      c("First", "Second", "Third")), collapse = ", ") else ""), by = award]
    won <- won[order(match(award, award_order))]
    
    tagList(
      div(class = "player-head", headshot(id), name_block(d$player_name[nrow(d)],
                                                          paste0(season_lbl(d$season[1]), " to ", season_lbl(d$season[nrow(d)]), ", ", paste(unique(unlist(strsplit(d$team, "/"))), collapse = "/")))),
      { h <- hof_info()[player_id == id]
      if (nrow(h)) div(class = "hof-line", span(class = "hof-tag", "HOF"),
                       sprintf("Hall of Fame, class of %s \u00b7 %s", season_lbl(h$year[1]), h$method[1])) },
      { l <- franchise_leaders()[player_id == id]
      if (nrow(l)) div(class = "hof-line leader-line",
                       lapply(seq_len(nrow(l)), function(i) span(class = "team-tag", title = l$name[i],
                                                                 img(src = sprintf("https://cdn.nba.com/logos/nba/%s/primary/L/logo.svg", l$team_id[i]), alt = l$franchise[i],
                                                                     onerror = sprintf("var s = this.parentNode; s.textContent = '%s'; s.classList.add('team-tag-text');", l$franchise[i])))),
                       paste0("All-time Evil points leader: ", paste(l$name, collapse = ", "))) },
      div(class = "stat-tiles",
          tile("Seasons", nrow(d)), tile("Games", format(sum(d$gp), big.mark = ",")),
          tile("Career Evil points", pts_fmt(sum(d$fpts)), gold = career_rec),
          tile("Best season", pts_fmt(best$fpts), season_lbl(best$season), gold = best_rec(best$season)),
          tile("Career high game", pts_fmt(hi$fpts), game_meta(hi), gold = hi_rec),
          tile("Career low game", pts_fmt(lo$fpts), game_meta(lo), gold = lo_rec)),
      h3(class = "player-sub", "Seasons"),
      div(class = "table-wrap", tags$table(class = "player-table",
                                           tags$thead(tags$tr(lapply(c("Season", "Team", "GP", "Evil pts", "Rank", "Biggest sources", "Awards"), tags$th))),
                                           tags$tbody(lapply(rev(seq_len(nrow(d))), function(i) {
                                             r <- d[i]
                                             tags$tr(
                                               tags$td(class = "pt-season", season_lbl(r$season), if (in_progress[i]) span(class = "tag-live", "so far")),
                                               tags$td(r$team), tags$td(r$gp), tags$td(class = paste("pt-pts", if (best_rec(r$season) || low_season_rec(r$season)) "gold-text"), pts_fmt(r$fpts)),
                                               tags$td(class = "pt-rank", paste0("#", r$season_rank)),
                                               tags$td(class = "pt-src", sources(r)), tags$td(class = "pt-awards", if (!is.na(r$awards)) r$awards))
                                           })))),
      h3(class = "player-sub", "Awards"),
      if (nrow(won)) tags$ul(class = "won-list", lapply(seq_len(nrow(won)), function(i) {
        r <- won[i]
        tags$li(span(class = "won-n", r$n), div(span(class = "won-name", r$award),
                                                span(class = "won-when", paste(c(seasons_won(r$seasons[[1]]), if (nzchar(r$teams)) r$teams), collapse = ". "))))
      })) else p(class = "lb-empty", "No awards yet."),
      p(class = "history-note", "Awards are counted for finished seasons only. ",
        "Seasons before ", season_lbl(pfd_tracked_from), " are marked * because fouls drawn weren\u2019t fully tracked."))
  })
  
  # ---- Teams page ----
  # Finished seasons from the history, plus this one from the live scores. NULL until build_history2.R has made it.
  team_data <- reactive({
    lv <- live(); h <- get_history(lv)
    if (is.null(h$teams) || lv$season %in% h$seasons) h$teams else team_summary(lv$games, lv$quarters, old = h$teams)
  })
  roster_view <- reactive(!identical(input$franchise_view, "Franchise Records"))
  output$teams_year <- renderText(if (roster_view() && nzchar(input$franchise_season)) input$franchise_season else "All-Time")
  
  # The seasons the picked team played, newest first. The season shown stays put when switching teams, if it can.
  observe({
    req(input$team_pick, team_data())
    seasons <- sort(unique(team_data()$seasons[franchise == input$team_pick]$season_year), decreasing = TRUE)
    keep <- isolate(input$franchise_season)
    updateSelectInput(session, "franchise_season", choices = seasons, selected = if (keep %in% seasons) keep else seasons[1])
  })
  
  # Logo and name, with the names the franchise has gone by
  output$team_head <- renderUI({
    req(input$team_pick)
    f <- franchises[franchise == input$team_pick]; now <- f[abbr == franchise]
    played <- unique(team_data()$seasons[franchise == input$team_pick, .(season_year, team)])
    played[, name := mapply(team_name, team, season_year)]
    past <- played[name != now$name]
    if (nrow(past)) past <- past[, .(from = min(season_year), to = max(season_year)), by = name][order(from)]
    div(class = "player-head team-head",
        div(class = "team-logo", img(src = sprintf("https://cdn.nba.com/logos/nba/%s/primary/L/logo.svg", now$team_id),
                                     alt = "", onerror = "this.remove()")),
        div(class = "lb-name", span(class = "lb-last", now$name),
            span(class = "lb-meta", if (nrow(past)) paste0("Formerly ", paste(sprintf("%s (%s to %s)",
                                                                                      past$name, gsub("-", "\u2011", past$from), gsub("-", "\u2011", past$to)), collapse = ", ")))))
  })
  
  output$team_page <- renderUI({
    td <- team_data()
    if (is.null(td)) return(p(class = "lb-empty", "Team records haven\u2019t been built yet. Run build_history2.R."))
    req(input$team_pick)
    f <- input$team_pick; now <- franchises[abbr == f]
    if (!roster_view())
      return(tagList(records_view(mark_all_time(franchise_records(td, f), records_all()), script = team_nickname(now$name)),
                     p(class = "history-note", paste0("Regular season records since 1996\u201197, counting only games played for the ",
                                                      now$name, ", including any city it played in before. Gold marks an all-time record for the whole league. ",
                                                      "* Fouls drawn weren\u2019t fully tracked before ", season_lbl(pfd_tracked_from), ", so those seasons run low."))))
    season <- input$franchise_season
    all <- td$seasons[season_year == season]
    d <- all[franchise == f][order(-fpts)]
    req(nrow(d))   # the season list is still catching up with a new team
    d[, rank := frank(-fpts, ties.method = "min")]
    # Other teams a player was on that season
    others <- all[player_id %in% d$player_id & franchise != f, .(also = paste(team, collapse = "/")), by = player_id]
    d[, also := NA_character_][others, on = "player_id", also := i.also]
    teams <- all[, .(fpts = sum(fpts)), by = franchise][, rank := frank(-fpts, ties.method = "min")]
    live_now <- season == live()$season && !season %in% get_history(live())$seasons
    # Gold: a season that is the all-time record for Evil points (most or fewest), and any stat that is an all-time season record
    at <- records_all()
    d[, is_record := row_keys(d, season_key) %in% row_keys(rbind(at$seasons[rank == 1], at$low_season[rank == 1], fill = TRUE), season_key)]
    sources <- function(r) {
      items <- source_items(r)
      HTML(paste(vapply(seq_along(items), function(k) {
        text <- htmltools::htmlEscape(gsub(" ", "\u00a0", items[[k]]))
        st <- names(items)[k]
        if (st %in% names(at$season_records) && row_keys(r, season_key) %in% row_keys(at$season_records[[st]], season_key))
          paste0('<span class="gold-text">', text, "</span>") else text
      }, ""), collapse = ", "))
    }
    evil_card(team_name(d$team[1], season), class = "month-card roster-card", script = season,
              note = paste0("Evil points with the team only", if (live_now) ", season so far"),
              div(class = "stat-tiles",
                  stat_tile("Team Evil points", pts_fmt(sum(d$fpts))),
                  stat_tile("Most Evil team", paste0("#", teams[franchise == f]$rank), paste("of", nrow(teams))),
                  stat_tile("Players", nrow(d))),
              leader_list(d, meta = function(r) paste0(games_fmt(r$gp), if (!is.na(r$also)) paste0(" \u00b7 also ", r$also)),
                          detail = sources),
              p(class = "history-note", "Gold marks an all-time record for the whole league."))
  })
  
  # Who has won each award the most times, over finished seasons
  output$accolades <- renderUI({
    archive <- get_history(live())$archive
    if (!length(archive)) return(p(class = "lb-empty", "Nobody yet."))
    w <- winners()
    tile <- function(award, note) {
      award_tile(award, note, award_leaders(w, award), value = function(r) r$n,
                 meta = function(r) seasons_won(r$seasons[[1]]), detail = function(r) r$detail)
    }
    tagList(div(class = "award-grid",
                evil_card("Most Awards Won", script = "All-Time",
                          note = "Finished seasons only. Ties in a season each get credit.",
                          div(class = "record-grid",
                              tile("Player of the Month", "Most months won"),
                              tile("All-Evil Selections", "Most times selected to an All-Evil Team"),
                              tile("Most Villainous Player", "Most seasons with the most Evil points"),
                              tile("Performance of the Year", "Most seasons with the highest scoring game"),
                              tile("Anti-Klay Award", "Most seasons with the highest scoring quarter"),
                              tile("Dark Lord of the Fourth", "Most seasons with the most fourth-quarter Evil points"),
                              tile(low_season_award, "Most seasons with the fewest Evil points"),
                              tile(low_game_award, "Most seasons with the fewest Evil points in a game"),
                              lapply(names(stat_awards), function(n) tile(n, "Most seasons leading the league"))))),
            p(class = "history-note",
              "Ties in wins go to the player with more in total across the seasons won. ",
              "* Fouls drawn weren't fully tracked before ", season_lbl(pfd_tracked_from), ", so those seasons run low."))
  })
  
  # Hall of Fame: retirements and fan votes come from data/hall_of_fame.csv, everything else from the archive
  output$hall <- renderUI({
    archive <- get_history(live())$archive
    if (!length(archive)) return(p(class = "lb-empty", "Nobody yet."))
    e <- hof_entries(); h <- hof_inductees(winners(), e); d <- h$d; inducted <- h$inducted
    d <- merge(d, e[, .(player_id, finalist)], by = "player_id", all.x = TRUE)
    finals <- d[is_retired & !player_id %in% inducted$player_id & (pts >= hof_finalist_pts | (!is.na(finalist) & nzchar(finalist)))][order(-pts, -first)]
    track <- d[!is_retired & (qualifies | pts >= hof_close)][order(-qualifies, -mvps, -pts)]
    locked <- track[qualifies == TRUE]; close <- track[qualifies == FALSE]
    rows <- function(x, score, method = FALSE) if (nrow(x)) tags$ul(class = "lb hof-list", lapply(seq_len(nrow(x)), function(i)
      hof_row(x[i], score(x[i]), if (method) x$method[i]))) else
        p(class = "lb-empty", "Nobody yet.")
    tagList(
      evil_card("Hall of Fame", script = "All-Time", note = "These players' villainous legacies will live on forever!",
                div(class = "hof-blurb",
                    p("A player can only be inducted into the Hall of Fame after retiring. There are three ways in for players, and one for everyone else:"),
                    tags$ul(
                      tags$li(tags$b("Most Villainous Player."), " Win MVP once and you are automatically in."),
                      tags$li(tags$b(paste0(hof_points, " All-Evil points.")), " First Team worth 3 points, Second Team 2 and Third Team 1. Get to 15 and you've got an auto-bid"),
                      tags$li(tags$b("Fan vote."), " Each year the fans vote in one retired player."),
                      tags$li(tags$b("League champion."), " Win the Andsometimes.y Evil Fantasy Basketball League to join these all-time villains!")))),
      if (nrow(champs <- hof_champions())) evil_card("League Champions", script = "Hall of Fame", note = "Winners of the andsometimes.y Evil Fantasy Basketball league",
                                                     tags$ul(class = "lb hof-list", lapply(seq_len(nrow(champs)), function(i) tags$li(div(class = "lb-row",
                                                                                                                                          div(class = "lb-body", name_block(champs$name[i], "League Champion"), div(class = "lb-score", champs$season[i]))),
                                                                                                                                      if (!is.na(champs$note[i]) && nzchar(champs$note[i])) div(class = "lb-sources", champs$note[i]))))),
      evil_card("Inducted", script = "Hall of Fame", note = "Season retired, or the year voted in by the fans",
                rows(inducted, function(r) if (r$fan && !r$qualifies) r$fan_vote else season_lbl(r$retired), method = TRUE)),
      if (hof_show_finalists()) evil_card("Fan Vote Finalists", script = "Retired",
                                          note = sprintf("%d of %d finalists. Retired players with %d or more All-Evil points are automatic; the rest are picked by hand.", nrow(finals), hof_finalist_n, hof_finalist_pts),
                                          rows(finals, function(r) paste0(r$pts, " pts"))),
      evil_card("On Track", script = "Still Playing",
                note = "Will be inducted the day they retire",
                rows(locked, function(r) "Qualified")),
      evil_card("Getting Close", script = "Still Playing",
                note = paste0(hof_close, " or more All-Evil points, but not there yet"),
                rows(close, function(r) paste0(r$pts, " pts"))),
      p(class = "history-note", "Counts finished seasons only. * Fouls drawn weren't fully tracked before ", season_lbl(pfd_tracked_from),
        ", so those seasons run low. Retirements and fan votes are added by hand."))
  })
}

shinyApp(ui, server)
