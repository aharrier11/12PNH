###############################################################################
# R/archive.R — back up everything ESPN has on the league, in plain files
#
# archive/<season>/*.csv        readable tables: games, lineups, drafts, moves
# archive/raw/<season>/*.json.gz  ESPN's own response for every week, untouched
#                               except that member accounts and login ids are
#                               removed (this repo is public)
#
# The first run saves every past season ESPN still offers. After that it adds the
# new week and re-saves the last two, in case of stat corrections. Files already
# saved are never deleted, even if ESPN stops offering them.
# Run after update_data.R.
###############################################################################

suppressMessages({library(ffscrapr); library(dplyr)})

swid <- trimws(Sys.getenv("ESPN_SWID")); s2 <- trimws(Sys.getenv("ESPN_S2"))
if (!startsWith(swid, "{")) swid <- paste0("{", swid, "}")
league <- Sys.getenv("LEAGUE_ID"); if (!nzchar(league)) league <- "556820"
d   <- readRDS("data/all_seasons_combined.rds")
now <- max(d$schedule$season)
last_week <- max(d$schedule$week[d$schedule$season == now])
connect <- function(season) espn_connect(season = season, league_id = league, swid = swid, espn_s2 = s2)

save_text <- function(text, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  if (file.exists(path)) { old <- paste(readLines(path, warn = FALSE), collapse = "\n"); if (identical(old, text)) return(FALSE) }
  con <- if (endsWith(path, ".gz")) gzfile(path, "w", compression = 9) else file(path, "w")
  on.exit(close(con)); writeLines(text, con, useBytes = TRUE); TRUE
}

# ── 1. Readable tables ───────────────────────────────────────────────────────
PRIVATE <- c("user_id", "user_name", "user_nickname", "co_owners", "logo")
source("R/names.R")
write_table <- function(x, season, name) {
  x <- as.data.frame(x)
  x <- x[, !names(x) %in% PRIVATE & !vapply(x, is.list, TRUE), drop = FALSE]
  # Drop any column holding ESPN account ids
  x <- x[, !vapply(x, function(v) is.character(v) && any(grepl("[0-9A-Fa-f]{8}-[0-9A-Fa-f]{4}-", v)), TRUE), drop = FALSE]
  if ("franchise_id" %in% names(x)) x <- cbind(manager = manager_names[x$franchise_id], x)
  path <- file.path("archive", season, paste0(name, ".csv"))
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  write.csv(x, path, row.names = FALSE, na = "", fileEncoding = "UTF-8")
}
tables <- c(schedule = "games", standings = "standings", starters = "lineups", draft = "draft",
            rosters = "end_of_season_rosters", scoring = "scoring_rules", franchises = "teams")
for (t in names(tables)) for (yr in unique(d[[t]]$season))
  write_table(d[[t]][d[[t]]$season == yr, ], yr, tables[[t]])
cat("Readable tables saved for", length(unique(d$schedule$season)), "seasons\n")

# ── 2. Adds, drops and trades (ESPN has these from 2019 on) ──────────────────
for (yr in 2019:now) {
  path <- file.path("archive", yr, "transactions.csv")
  if (yr < now && file.exists(path)) next
  tryCatch({
    x <- suppressWarnings(ff_transactions(connect(yr), limit = 2000))
    if (!is.null(x) && nrow(x) > 0) { write_table(x, yr, "transactions"); cat("  ", yr, "transactions:", nrow(x), "\n") }
    else cat("  ", yr, "transactions: none offered\n")
  }, error = function(e) cat("  ", yr, "transactions not available:", conditionMessage(e), "\n"))
}

# ── 3. ESPN's raw data ───────────────────────────────────────────────────────
scrub <- function(x) {
  x$members <- NULL
  txt <- as.character(jsonlite::toJSON(x, auto_unbox = TRUE, digits = NA, null = "null"))
  gsub("\\{?[0-9A-Fa-f]{8}-[0-9A-Fa-f]{4}-[0-9A-Fa-f]{4}-[0-9A-Fa-f]{4}-[0-9A-Fa-f]{12}\\}?", "removed", txt)
}
fetch <- function(season, path, ...) tryCatch({
  r <- suppressWarnings(espn_getendpoint(connect(season), ...))
  if (httr::status_code(r$response) != 200) stop("HTTP ", httr::status_code(r$response))
  save_text(scrub(r$content), path); TRUE
}, error = function(e) { cat("  ", season, basename(path), "not available:", conditionMessage(e), "\n"); FALSE })

LEAGUE_VIEWS <- c(settings = "mSettings", teams = "mTeam", draft = "mDraftDetail", matchups = "mMatchupScore")
saved <- 0
for (yr in sort(unique(d$schedule$season), decreasing = TRUE)) {
  raw <- file.path("archive", "raw", yr)
  for (v in names(LEAGUE_VIEWS)) {
    path <- file.path(raw, paste0(v, ".json.gz"))
    if (yr < now && file.exists(path)) next
    saved <- saved + fetch(yr, path, view = LEAGUE_VIEWS[[v]])
  }
  if (yr < 2018) next                       # ESPN no longer has weekly lineups before 2018
  weeks <- if (yr == now) seq_len(last_week) else seq_len(max(d$schedule$week[d$schedule$season == yr]))
  misses <- 0
  for (w in weeks) {
    path <- file.path(raw, sprintf("week_%02d.json.gz", w))
    if (file.exists(path) && !(yr == now && w > last_week - 2)) next
    ok <- fetch(yr, path, view = "mBoxscore", scoringPeriodId = w)
    saved <- saved + ok; misses <- if (ok) 0 else misses + 1
    if (misses >= 3) break
  }
}
size <- sum(file.size(list.files("archive", recursive = TRUE, full.names = TRUE)))
cat("Raw files fetched this run:", saved, "| archive size:", round(size / 1e6, 1), "MB\n")
