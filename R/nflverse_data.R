###############################################################################
# R/nflverse_data.R — Download & prep nflverse data for joins
#
# Run ONCE (or periodically) to create data/nflverse_joined.rds
# Requires: nflreadr, nflplotR, dplyr, tidyr
#
# What this produces:
#   - week_dates:     season + week → actual gameday (month)
#   - player_ids:     espn_id → gsis_id + headshot_url + college + birth_date
#   - team_info:      team_abbr → logo URL + colors
#   - opponent_ranks: season + week + opponent + pos → OPRK (opp position rank)
#   - player_weekly:  gsis_id + season + week → full nflverse stats
###############################################################################

library(nflreadr)
library(dplyr)
library(tidyr)

# September onward = this year's season; January-August = last year's
last_season <- as.integer(format(Sys.Date(), "%Y")) -
  (as.integer(format(Sys.Date(), "%m")) < 9)

cat("═══════════════════════════════════════════════════════════════\n")
cat("Downloading nflverse data...\n")
cat("═══════════════════════════════════════════════════════════════\n\n")

# ── 1. GAME DATES (season + week → actual date + month) ─────────────────────
cat("1. Loading NFL schedules for game dates...\n")
nfl_schedule <- load_schedules(seasons = 2011:last_season)

# One row per season + week with the primary gameday (Sunday)
# Multiple games per week — take the first Sunday (or earliest day)
week_dates <- nfl_schedule %>%
  filter(game_type == "REG" | game_type == "POST" | 
         game_type == "WC" | game_type == "DIV" | 
         game_type == "CON" | game_type == "SB") %>%
  mutate(gameday = as.Date(gameday)) %>%
  summarise(
    gameday = min(gameday, na.rm = TRUE),
    .by = c(season, week)
  ) %>%
  mutate(
    game_month = as.integer(format(gameday, "%m")),
    month = case_when(
      game_month == 9  ~ "Sep",
      game_month == 10 ~ "Oct",
      game_month == 11 ~ "Nov",
      game_month >= 12 | game_month <= 2 ~ "Dec+",
      TRUE ~ "Other"
    )
  ) %>%
  arrange(season, week)

cat("   ", nrow(week_dates), "season-week date mappings\n")

# ── 2. PLAYER ID CROSSWALK (espn_id → gsis_id + headshot) ───────────────────
cat("2. Loading rosters for player IDs and headshots...\n")

# Load rosters for all available seasons
all_rosters <- bind_rows(lapply(2011:last_season, function(yr) {
  tryCatch({
    r <- load_rosters(seasons = yr)
    r$season <- yr
    # Force columns that change type across seasons to character
    for (col in c("jersey_number", "espn_id", "yahoo_id", "rotowire_id",
                  "pff_id", "pfr_id", "fantasy_data_id", "sleeper_id",
                  "height", "weight", "draft_number", "entry_year",
                  "rookie_year", "ngs_position", "status_description_abbr",
                  "gsis_it_id", "smart_id", "esb_id")) {
      if (col %in% names(r)) r[[col]] <- as.character(r[[col]])
    }
    r
  }, error = function(e) { cat("   Skipping", yr, ":", e$message, "\n"); NULL })
}))

# Deduplicate: one row per espn_id with latest headshot_url
player_ids <- all_rosters %>%
  filter(!is.na(espn_id)) %>%
  # Take most recent season's data for each player
  arrange(desc(season)) %>%
  distinct(espn_id, .keep_all = TRUE) %>%
  select(
    espn_id, gsis_id, full_name, position,
    headshot_url, birth_date, height, weight,
    college, years_exp, draft_club, draft_number,
    team
  ) %>%
  mutate(espn_id = as.character(espn_id))

cat("   ", nrow(player_ids), "unique players with ESPN IDs\n")

# ── 3. TEAM INFO (logos + colors) ───────────────────────────────────────────
cat("3. Loading team info for logos and colors...\n")
team_info <- tryCatch({
  load_teams(current = TRUE)
}, error = function(e) {
  # Fallback: construct manually from nfldata
  tibble(
    team_abbr = c("ARI","ATL","BAL","BUF","CAR","CHI","CIN","CLE",
                   "DAL","DEN","DET","GB","HOU","IND","JAX","KC",
                   "LV","LAC","LAR","MIA","MIN","NE","NO","NYG",
                   "NYJ","PHI","PIT","SF","SEA","TB","TEN","WAS"),
    team_name = paste0(team_abbr, " (fallback)"),
    team_logo_espn = paste0(
      "https://a.espncdn.com/i/teamlogos/nfl/500/scoreboard/",
      tolower(team_abbr), ".png"
    )
  )
})

# Ensure we have a logo URL column
if (!"team_logo_espn" %in% names(team_info)) {
  team_info$team_logo_espn <- paste0(
    "https://a.espncdn.com/i/teamlogos/nfl/500/scoreboard/",
    tolower(team_info$team_abbr), ".png"
  )
}

cat("   ", nrow(team_info), "teams loaded\n")

# ── 4. PLAYER WEEKLY STATS (for opponent analysis / OPRK) ───────────────────
cat("4. Loading player stats for opponent rank calculations...\n")

player_stats <- bind_rows(lapply(2018:last_season, function(yr) {
  tryCatch({
    load_player_stats(seasons = yr, stat_type = "offense")
  }, error = function(e) NULL)
}))

cat("   ", nrow(player_stats), "player-week stat rows\n")

# ── 5. COMPUTE OPRK (Opponent Position Rank) ────────────────────────────────
cat("5. Computing opponent position ranks (OPRK)...\n")

# Fantasy points allowed by defense, by position, by week
# A defense's "allowed" = points scored by opposing players of position X
def_allowed <- player_stats %>%
  filter(position %in% c("QB", "RB", "WR", "TE"),
         season_type == "REG") %>%
  # Points scored AGAINST the opponent_team (i.e. the defense)
  summarise(
    fantasy_pts_allowed = sum(fantasy_points_ppr, na.rm = TRUE),
    .by = c(season, week, opponent_team, position)
  )

# Season-long average allowed per position per defense
def_season_avg <- def_allowed %>%
  summarise(
    avg_pts_allowed = mean(fantasy_pts_allowed, na.rm = TRUE),
    .by = c(season, opponent_team, position)
  )

# Rank: 1 = toughest defense (allows fewest), 32 = easiest
oprk <- def_season_avg %>%
  mutate(
    oprk = rank(avg_pts_allowed, ties.method = "min"),
    .by = c(season, position)
  ) %>%
  rename(defense = opponent_team)

cat("   OPRK computed for", n_distinct(oprk$season), "seasons\n")

# Also compute weekly OPRK (rolling or weekly)
oprk_weekly <- def_allowed %>%
  # Running average up to each week
  arrange(season, opponent_team, position, week) %>%
  mutate(
    cum_avg_allowed = cumsum(fantasy_pts_allowed) / seq_along(fantasy_pts_allowed),
    .by = c(season, opponent_team, position)
  ) %>%
  mutate(
    oprk_weekly = rank(cum_avg_allowed, ties.method = "min"),
    .by = c(season, week, position)
  ) %>%
  rename(defense = opponent_team) %>%
  select(season, week, defense, position, oprk_weekly, cum_avg_allowed)

cat("   Weekly OPRK computed\n")

# ── 6. SAVE EVERYTHING ──────────────────────────────────────────────────────
cat("\n6. Saving nflverse data...\n")

nflverse_data <- list(
  week_dates    = week_dates,
  player_ids    = player_ids,
  team_info     = team_info,
  oprk          = oprk,
  oprk_weekly   = oprk_weekly,
  player_stats  = player_stats,
  all_rosters   = all_rosters
)

saveRDS(nflverse_data, "data/nflverse_joined.rds")
cat("   Saved to data/nflverse_joined.rds\n")
cat("\n════════════════════════════════════════════════════════════\n")
cat("Done! nflverse data ready for joining.\n")
cat("════════════════════════════════════════════════════════════\n")
