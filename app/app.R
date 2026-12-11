# Evil Fantasy Basketball
# Run from RStudio with "Run App", or: Rscript -e "shiny::runApp('app', launch.browser = TRUE)"
#
# Data:  data/live.rds     current season, rebuilt by ../refresh_live.R. The published site downloads newer
#                          copies from the live-data branch on GitHub, which ../publish_live.R updates.
#        data/history.rds  completed seasons, built once by ../build_history.R. ../refresh_live.R adds each new one.
# Text:  about.md          the About page
# Rules: R/scoring.R       point values (Shiny loads this file automatically)

library(shiny)
library(bslib)

refresh_minutes <- 30   # while the app is open, look for new games this often

# Completed seasons: the copy that came with the downloaded scores, unless this app's own was built later
get_history <- function(live) {
  own <- readRDS("data/history.rds"); sent <- live$history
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

# Start refresh_live.R in the background if it hasn't been tried in the last `refresh_minutes`.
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
  system2(rscript, "refresh_live.R", wait = FALSE, stdout = log, stderr = log)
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

# All-Evil team 1, 2 or 3: the next two guards, next two forwards and next center by Evil points.
# Ties go to the player who needed fewer games.
all_evil_team <- function(totals, team) {
  pick <- function(p, ranks) totals[pos == p][order(-fpts, gp)][ranks][!is.na(player_id)]
  pair <- c(2 * team - 1, 2 * team)
  rbind(pick("G", pair)[, spot := paste0("g", seq_len(.N))],
        pick("F", pair)[, spot := paste0("f", seq_len(.N))],
        pick("C", team)[, spot := rep("c", .N)])
}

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
  with_new <- function(old, d, stats) record_holders(unique(rbind(rbindlist(old), d, fill = TRUE)), stats)
  list(games = top_n(rbind(history$top_games, new, fill = TRUE)),
       seasons = top_n(rbind(history$season_tot, new_seasons)),
       career = top_n(career),
       quarter = top_n(rbind(history$top_quarters, new_quarters, fill = TRUE), 1),
       fourth = top_n(rbind(history$fourth_tot, total_by_player(new_quarters[period == 4], "season_year")), 1),
       game_records = with_new(history$game_records, new, game_record_stats),
       season_records = with_new(history$season_records, new_seasons, season_record_stats))
}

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

# Official NBA photo, looked up by player id. If there isn't one, the plain silhouette behind it shows.
headshot <- function(player_id = NULL) {
  div(class = "headshot",
      if (!is.null(player_id))
        img(src = sprintf("https://cdn.nba.com/headshots/nba/latest/260x190/%d.png", as.integer(player_id)),
            alt = "", onerror = "this.remove()"))
}

# "Shareef Abdur-Rahim" -> small "Shareef", big "Abdur-Rahim"
name_block <- function(name, meta) {
  first <- if (grepl(" ", name)) sub(" .*", "", name) else ""
  div(class = "lb-name",
      span(class = "lb-first", first), " ",
      span(class = "lb-last", sub("^\\S+ ", "", name)),
      span(class = "lb-meta", meta))
}

# Ranked rows: [rank] [score] [name] [photo], with a line of detail underneath.
# By default the score is Evil points and the detail is what earned them.
leader_list <- function(d, meta, score = function(r) pts_fmt(r$fpts), detail = top_sources) {
  if (!nrow(d)) return(p(class = "lb-empty", "Nobody yet."))
  tags$ol(class = "lb", lapply(seq_len(nrow(d)), function(i) {
    r <- d[i]
    tags$li(
      div(class = "lb-row",
          div(class = "lb-rank", r$rank),
          div(class = "lb-body",
              div(class = "lb-score", score(r)),
              name_block(r$player_name, meta(r)),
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
            name_block(winner$player_name, season_meta(winner)),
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
    tags$li(
      div(class = "lb-row",
          div(class = paste(c("lb-rank record-count", class), collapse = " "), value(r)),
          div(class = "lb-body", name_block(r$player_name, NULL), headshot(r$player_id))),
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

# Small award for the most of one counted stat, with Evil points underneath
stat_award <- function(award, stat, what, totals) {
  award_tile(award, paste("Most", what), top_stat(totals, stat), value = function(r) r[[stat]], meta = season_meta,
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
      tags$li(class = paste0("spot spot-", r$spot),
        div(class = "spot-photo", headshot(r$player_id)),
        div(class = "spot-plate",
          name_block(r$player_name, paste0(c(G = "Guard", F = "Forward", C = "Center")[[r$pos]], ", ", r$team)),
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

# ---- Page ----------------------------------------------------------------------------------------

ui <- page_navbar(
  title = span(class = "nav-brand", "Evil Fantasy Basketball"),
  window_title = paste("Evil Fantasy Basketball", SEASON),
  id = "section",
  fillable = FALSE,
  theme = bs_theme(version = 5, bg = "#060d22", fg = "#f2e8d5", primary = "#e8701f"),
  header = tagList(
    tags$head(
      tags$link(rel = "stylesheet", href = paste0(
        "https://fonts.googleapis.com/css2?family=Grenze+Gotisch:wght@700;800&family=Great+Vibes",
        "&family=Oswald:wght@400;500;600&family=Libre+Baskerville:ital,wght@0,400;0,700;1,400&display=swap")),
      tags$link(rel = "stylesheet", href = paste0("style.css?v=", as.integer(file.mtime("www/style.css"))))),
    div(class = "hero",
        brand("lg", h1),
        img(class = "hero-ball", src = "basketball.png", alt = "A basketball wearing glasses"),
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

  nav_panel("Player of the Month",
    evil_card("Player of the Month", class = "month-card", note = "Most points in each calendar month",
      uiOutput("months"))),

  nav_panel("Award Race", uiOutput("awards")),

  nav_panel("All-Evil Teams",
    evil_card("All-Evil Teams", class = "team-card", note = "The team you DON'T want to see your favorite player on",
      navset_pill(id = "team",
        nav_panel("First Team", uiOutput("team1")),
        nav_panel("Second Team", uiOutput("team2")),
        nav_panel("Third Team", uiOutput("team3")))),
    p(class = "history-note",
      "Players listed at two positions are put at their primary position.")),

  nav_panel("History",
    uiOutput("records"),
    p(class = "history-note", paste0(
      "Regular season records since 1996\u201197. * Fouls drawn weren't fully tracked before ",
      season_lbl(pfd_tracked_from), ". For those seasons, only fouls where a player shoots free throws could be found, so scores ",
      "run low. We're working to capture the rest."))
  )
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

  output$months <- renderUI({
    totals <- month_totals()
    this_month <- as.Date(format(Sys.Date(), "%Y-%m-01"))
    tags$ol(class = "lb", lapply(as.list(month_table(live()$season)$start), function(m) {
      top <- totals[start == m]
      if (!nrow(top)) return(month_row(m))
      top <- top_n(top, 1)   # more than one row only if players tie
      lapply(seq_len(nrow(top)), function(i) month_row(m, top[i], leading = m == this_month))
    }))
  })

  # To add an award, add a line to one of the two small-award cards
  output$awards <- renderUI({
    games <- live()$games
    totals <- total_by_player(games)
    quarters <- live()$quarters
    tagList(
      div(class = "award-grid award-race",
        evil_card("Most Villainous Player", note = "Most Evil points",
                  award_list(top_n(totals), season_meta)),
        evil_card("Performance of the Year", note = "Most Evil points in one game",
                  award_list(top_n(games), game_meta))),
      div(class = "award-grid award-race",
        evil_card("Stat Leaders", div(class = "record-grid",
          points_award("Anti-Klay Award", "Most Evil points in one quarter", top_n(quarters), quarter_meta),
          points_award("Dark Lord of the Fourth", "Most fourth-quarter Evil points",
                       top_n(total_by_player(quarters[period == 4])), fourth_meta),
          stat_award("Swat Magnet", "blka", "times blocked", totals),
          stat_award("Kris Kringle Award", "tov", "turnovers", totals),
          stat_award("Bricklayer Award", "fg3mi", "missed threes", totals),
          stat_award("Hack-a-Shaq Award", "ftmi", "missed free throws", totals))),
        evil_card("Foul Trouble", div(class = "record-grid",
          stat_award("Early Shower", "ej", "ejections", totals),
          stat_award("Bad Noodle Award", "flag", "flagrant fouls", totals),
          stat_award("NBA\u2019s Biggest Donor", "tech", "technical fouls", totals),
          stat_award("Hacker Award", "pf", "fouls", totals),
          stat_award("Teacher\u2019s Pet", "pfd", "fouls drawn", totals)))),
      p(class = "history-note",
        "Overtime and losses don\u2019t count toward quarters. ",
        "When players tie on a counted stat, the tiebreaker is Evil points."))
  })

  season_positions <- reactive({
    totals <- total_by_player(live()$games)
    totals[live()$positions, on = "player_id", pos := i.pos]
    totals
  })
  output$team1 <- renderUI(lineup(all_evil_team(season_positions(), 1)))
  output$team2 <- renderUI(lineup(all_evil_team(season_positions(), 2)))
  output$team3 <- renderUI(lineup(all_evil_team(season_positions(), 3)))

  output$records <- renderUI({
    r <- all_time(live())
    # Seasons before fouls drawn were tracked get an asterisk
    game <- function(x) paste0(game_meta(x), if (x$season_year < pfd_tracked_from) "*")
    season <- function(x) paste0(season_lbl(x$season_year), ", ", season_meta(x))
    quarter <- function(x) paste0(quarter_meta(x), if (x$season_year < pfd_tracked_from) "*")
    fourth <- function(x) paste0(season_lbl(x$season_year), ", ", fourth_meta(x))
    career <- function(x) paste0(season_lbl(x$first_season), " to ", season_lbl(x$last_season), ", ", games_fmt(x$gp))
    tagList(
      div(class = "award-grid award-race",
        evil_card("Single Games", script = "All-Time", award_list(r$games, game)),
        evil_card("Single Seasons", script = "All-Time", award_list(r$seasons, season)),
        evil_card("Points Leaders", script = "All-Time", award_list(r$career, career))),
      div(class = "award-grid",
        evil_card("Single-Game Records", script = "All-Time",
                  div(class = "record-grid",
                      points_record("Evil points in a quarter", r$quarter, quarter),
                      record_list(r$game_records, game))),
        evil_card("Single-Season Records", script = "All-Time",
                  div(class = "record-grid",
                      points_record("Fourth-quarter Evil points", r$fourth, fourth),
                      record_list(r$season_records, season)))))
  })
}

shinyApp(ui, server)
