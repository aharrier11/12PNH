###############################################################################
# R/update_data.R — Pull the current season from ESPN into the archive
#
# Called by GitHub Actions. Reads credentials from environment variables.
# Only the current season is pulled. Earlier seasons stay exactly as archived,
# so a failed pull (or ESPN dropping old seasons) can never erase them.
###############################################################################

library(ffscrapr)
library(dplyr)

archive_path <- "data/all_seasons_combined.rds"

env_or <- function(name, default) {
  value <- Sys.getenv(name)
  if (nzchar(value)) value else default
}
league_id <- env_or("LEAGUE_ID", "556820")
swid      <- env_or("ESPN_SWID", NA_character_)
espn_s2   <- env_or("ESPN_S2", NA_character_)

if (is.na(swid) || is.na(espn_s2)) {
  stop("ESPN_SWID and/or ESPN_S2 is not set. Add both under repo Settings > ",
       "Secrets and variables > Actions.")
}

# September onward = this year's season; January-August = last year's
today  <- Sys.Date()
season <- as.integer(format(today, "%Y")) - (as.integer(format(today, "%m")) < 9)
cat("Updating season", season, "\n")

# ── Which NFL weeks are finished? (skip weeks still being played) ────────────
finished_weeks <- nflreadr::load_schedules(seasons = season) %>%
  filter(game_type == "REG") %>%
  summarise(done = all(!is.na(result)), .by = week) %>%
  filter(done) %>%
  pull(week)

if (length(finished_weeks) == 0) {
  cat("No finished weeks yet. Archive left unchanged.\n")
  quit(save = "no", status = 0)
}

# ── Pull ─────────────────────────────────────────────────────────────────────
conn <- espn_connect(season = season, league_id = league_id,
                     swid = swid, espn_s2 = espn_s2)

pull <- function(name, expr, required = FALSE) {
  tryCatch({
    x <- expr
    if (is.data.frame(x)) x$season <- season
    cat("  ", name, "ok\n")
    x
  }, error = function(e) {
    if (required) {
      stop("Could not pull ", name, " from ESPN: ", conditionMessage(e),
           "\nIf this says 401 or 'not authorized', the ESPN cookies have ",
           "expired: refresh the ESPN_SWID and ESPN_S2 secrets.", call. = FALSE)
    }
    cat("  ", name, "FAILED, keeping archived copy:", conditionMessage(e), "\n")
    NULL
  })
}

league_info <- pull("league_info", ff_league(conn), required = TRUE)
fresh <- list(
  franchises        = pull("franchises", ff_franchises(conn), required = TRUE),
  schedule          = pull("schedule",   ff_schedule(conn),   required = TRUE),
  standings         = pull("standings",  ff_standings(conn),  required = TRUE),
  starters          = pull("starters",
                           ff_starters(conn, weeks = seq_len(max(finished_weeks))),
                           required = TRUE),
  rosters           = pull("rosters", ff_rosters(conn)),
  scoring           = pull("scoring", ff_scoring(conn)),
  draft             = pull("draft",   ff_draft(conn)),
  starter_positions = pull("starter_positions", ff_starter_positions(conn))
)
fresh$schedule <- filter(fresh$schedule, week %in% finished_weeks)
fresh$starters <- filter(fresh$starters, week %in% finished_weeks)

if (nrow(fresh$schedule) == 0 || nrow(fresh$starters) == 0) {
  stop("ESPN returned no games or lineups for ", season, ". Archive left unchanged.")
}

# ── Swap this season into the archive ────────────────────────────────────────
archive <- readRDS(archive_path)
this_season <- season
for (field in names(fresh)) {
  if (!is.null(fresh[[field]])) {
    archive[[field]] <- archive[[field]] %>%
      filter(season != this_season) %>%
      bind_rows(fresh[[field]])
  }
}
archive$league_info[[as.character(season)]] <- league_info

saveRDS(archive, archive_path)
cat("Done. Season", season, "saved through week", max(fresh$schedule$week), "\n")
