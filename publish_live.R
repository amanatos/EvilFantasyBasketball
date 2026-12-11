# Update the published site: fetch and score new games, then put the scores and the all-time records in one
# file on the repo's live-data branch. The site downloads it from there, so nothing has to be republished.
# The branch only ever holds the latest file. Your own files, commits and branch aren't touched.
# update_site.cmd runs this on a schedule. It can also be run by hand. It has to run on a home computer,
# because the NBA stats site doesn't answer GitHub's servers.
# Usage: Rscript publish_live.R              fetch, score, publish
#        Rscript publish_live.R --no-fetch   only publish the live.rds that is already here

git <- function(...) {
  out <- suppressWarnings(system2("git", c(...), stdout = TRUE))
  if (!is.null(attr(out, "status"))) stop("git ", ..1, " failed")
  invisible(out)
}

if (!"--no-fetch" %in% commandArgs(trailingOnly = TRUE)) {
  source("refresh_live.R")

  # The season starts in late October. Until then there is nothing to fetch.
  if (format(Sys.Date(), "%m") == "10") {
    played <- tryCatch(hoopR::nba_playergamelogs(season = current_season(), player_id = "")[[1]], error = function(e) NULL)
    if (!NROW(played)) { message("No games yet this season"); quit(status = 0) }
  }

  refresh_live()

  # A game without play-by-play would be missing its technicals, flagrants and ejections
  live <- readRDS("app/data/live.rds")
  got <- sub("\\.rds$", "", list.files(file.path("data/hoopr_cache", live$season)))
  missing <- setdiff(live$games$game_id, got)
  if (length(missing)) stop("no play-by-play yet for ", length(missing), " games, so nothing was published")
}

# Build a one-file commit in a temporary index, so whatever you have staged stays as it is
Sys.setenv(GIT_INDEX_FILE = tempfile("index"))
file <- tempfile(fileext = ".rds")
saveRDS(c(readRDS("app/data/live.rds"), list(history = readRDS("app/data/history.rds"))), file)
blob <- git("hash-object", "-w", "--no-filters", shQuote(normalizePath(file, "/")))
published <- tryCatch(git("rev-parse", "--verify", "--quiet", "origin/live-data:live.rds"), error = function(e) "")
if (identical(blob[1], published[1])) { message("Nothing new to publish"); quit(status = 0) }
git("update-index", "--add", "--cacheinfo", paste0("100644,", blob, ",live.rds"))
tree <- git("write-tree")
commit <- git("commit-tree", tree, "-m", shQuote("Update scores"))
git("push", "--force", "origin", paste0(commit, ":refs/heads/live-data"))
message("Published to the live-data branch")
