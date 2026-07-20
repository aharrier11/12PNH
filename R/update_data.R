###############################################################################
# R/update_data.R — Pull latest ESPN data and rebuild combined RDS
#
# Called by GitHub Actions. Reads credentials from environment variables.
###############################################################################

library(ffscrapr)
library(dplyr)
library(purrr)

league_id <- Sys.getenv("LEAGUE_ID")
swid      <- Sys.getenv("ESPN_SWID")
espn_s2   <- Sys.getenv("ESPN_S2")

# Determine current season (March+ = current year, else previous)
current_year <- as.integer(format(Sys.Date(), "%Y"))
current_month <- as.integer(format(Sys.Date(), "%m"))
current_season <- if (current_month >= 3) current_year else current_year - 1L

first_year <- 2011

cat("Updating data for seasons", first_year, "to", current_season, "\n")

dir.create("data", showWarnings = FALSE)

# ── Pull function (same as in espn_pull.R) ───────────────────────────────────
pull_season <- function(year) {
  cat("  Pulling", year, "... ")
  conn <- espn_connect(season = year, league_id = league_id,
                       swid = swid, espn_s2 = espn_s2)

  league_info <- tryCatch(ff_league(conn), error = function(e) NULL)
  if (is.null(league_info)) { cat("SKIP\n"); return(NULL) }

  reg_weeks <- if (!is.null(league_info$reg_season_weeks)) {
    league_info$reg_season_weeks
  } else {
    ifelse(year >= 2021, 14, 13)
  }

  list(
    league_info       = league_info,
    franchises        = tryCatch({ x <- ff_franchises(conn); x$season <- year; x }, error = function(e) NULL),
    schedule          = tryCatch({ x <- ff_schedule(conn); x$season <- year; x }, error = function(e) NULL),
    standings         = tryCatch({ x <- ff_standings(conn); x$season <- year; x }, error = function(e) NULL),
    starters          = tryCatch(
      { x <- ff_starters(conn, weeks = 1:(reg_weeks + 4)); x$season <- year; x },
      error = function(e) {
        tryCatch({ x <- ff_starters(conn, weeks = 1:reg_weeks); x$season <- year; x },
                 error = function(e2) NULL)
      }
    ),
    rosters           = tryCatch({ x <- ff_rosters(conn); x$season <- year; x }, error = function(e) NULL),
    scoring           = tryCatch({ x <- ff_scoring(conn); x$season <- year; x }, error = function(e) NULL),
    draft             = tryCatch({ x <- ff_draft(conn); x$season <- year; x }, error = function(e) NULL),
    starter_positions = tryCatch({ x <- ff_starter_positions(conn); x$season <- year; x }, error = function(e) NULL)
  )
}

# ── Pull all seasons ─────────────────────────────────────────────────────────
all_seasons <- list()
for (year in first_year:current_season) {
  result <- pull_season(year)
  if (!is.null(result)) all_seasons[[as.character(year)]] <- result
  Sys.sleep(1)
}

# ── Combine ──────────────────────────────────────────────────────────────────
safe_bind <- function(field) {
  dfs <- compact(map(all_seasons, field))
  if (length(dfs) == 0) return(NULL)
  bind_rows(dfs)
}

combined <- list(
  franchises        = safe_bind("franchises"),
  schedule          = safe_bind("schedule"),
  standings         = safe_bind("standings"),
  starters          = safe_bind("starters"),
  rosters           = safe_bind("rosters"),
  scoring           = safe_bind("scoring"),
  draft             = safe_bind("draft"),
  starter_positions = safe_bind("starter_positions"),
  league_info       = compact(map(all_seasons, "league_info"))
)

saveRDS(combined, "data/all_seasons_combined.rds")
cat("\nDone! Saved data/all_seasons_combined.rds\n")
cat("Seasons:", paste(names(all_seasons), collapse = ", "), "\n")
```
