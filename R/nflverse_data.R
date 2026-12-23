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
#   - fantasy_weekly: every player's score each week under OUR scoring, 2011+
#                     (so draft picks get full-season totals, not just weeks started)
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

player_stats <- bind_rows(lapply(2011:last_season, function(yr) {
  tryCatch({
    load_player_stats(seasons = yr)
  }, error = function(e) NULL)
}))

cat("   ", nrow(player_stats), "player-week stat rows\n")

# ── 5. COMPUTE OPRK (Opponent Position Rank) ────────────────────────────────
cat("5. Computing opponent position ranks (OPRK)...\n")

# Fantasy points allowed by defense, by position, by week
# A defense's "allowed" = points scored by opposing players of position X
def_allowed <- player_stats %>%
  filter(position %in% c("QB", "RB", "WR", "TE"),
         season_type == "REG", season >= 2018) %>%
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

# ── 6. FANTASY POINTS UNDER OUR SCORING ─────────────────────────────────────
# Rebuilds ESPN's score from box-score stats. Checked against ESPN's own numbers
# for every rostered player since 2018: 99%+ of QB/RB/WR/TE/K weeks match exactly,
# about 90% for D/ST.
cat("6. Scoring every player-week with league rules...\n")
z <- function(x) coalesce(as.numeric(x), 0)

reg_stats <- player_stats %>% filter(season_type == "REG")

skill_weekly <- reg_stats %>%
  filter(position %in% c("QB", "RB", "WR", "TE", "K", "FB") |
         z(passing_yards) + z(rushing_yards) + z(receiving_yards) > 0) %>%
  transmute(
    season, week, gsis_id = player_id, player = player_display_name,
    npos = if_else(position == "FB", "RB", position), team,
    pass_yds = z(passing_yards), pass_td = z(passing_tds),
    pass_int = z(passing_interceptions),
    rush_att = z(carries), rush_yds = z(rushing_yards), rush_td = z(rushing_tds),
    rec = z(receptions), targets = z(targets),
    rec_yds = z(receiving_yards), rec_td = z(receiving_tds),
    fum_lost = z(sack_fumbles_lost) + z(rushing_fumbles_lost) + z(receiving_fumbles_lost),
    other_td = z(special_teams_tds) + z(fumble_recovery_tds),
    fg_made = z(fg_made), fg_miss = z(fg_missed) + z(fg_blocked),
    pts = pass_yds * 0.05 + pass_td * 4 - pass_int * 2 + 2 * z(passing_2pt_conversions) +
      rush_yds * 0.1 + rush_td * 6 + 2 * z(rushing_2pt_conversions) +
      rec + rec_yds * 0.1 + rec_td * 6 + 2 * z(receiving_2pt_conversions) +
      other_td * 6 - fum_lost * 2 +
      case_when(pass_yds >= 400 ~ 4, pass_yds >= 300 ~ 2, TRUE ~ 0) +
      case_when(rush_yds >= 200 ~ 4, rush_yds >= 100 ~ 2, TRUE ~ 0) +
      case_when(rec_yds  >= 200 ~ 4, rec_yds  >= 100 ~ 2, TRUE ~ 0) +
      fg_made * 3 - fg_miss + z(pat_made) - z(pat_missed) - z(pat_blocked)
  )

reg_games <- nfl_schedule %>% filter(game_type == "REG", !is.na(result))
allowed <- bind_rows(
  reg_games %>% transmute(season, week, team = home_team, opp = away_team, pa = away_score),
  reg_games %>% transmute(season, week, team = away_team, opp = home_team, pa = home_score)
)
def_stats <- reg_stats %>%
  summarise(
    base = sum(z(def_sacks)) + 2 * sum(z(def_interceptions)) + 2 * sum(z(fumble_recovery_opp)) +
      6 * sum(z(def_tds)) + 6 * sum(z(special_teams_tds)) + 2 * sum(z(def_safeties)) +
      2 * sum(z(def_punt_blocks) + z(def_fg_blocks) + z(def_pat_blocks)),
    not_on_def = 6 * sum(z(def_tds)) + 2 * sum(z(def_safeties)),
    .by = c(season, week, team)
  )
dst_weekly <- allowed %>%
  mutate(across(c(team, opp), ~recode(.x, OAK = "LV", SD = "LAC", STL = "LA"))) %>%
  left_join(def_stats %>% select(-not_on_def), by = c("season", "week", "team")) %>%
  left_join(def_stats %>% select(season, week, opp = team, not_on_def),
            by = c("season", "week", "opp")) %>%
  mutate(pa = pa - z(not_on_def)) %>%
  transmute(
    season, week, gsis_id = paste0("DST_", team), player = paste(team, "D/ST"),
    npos = "DST", team,
    pts = z(base) + case_when(pa <= 0 ~ 5, pa <= 6 ~ 4, pa <= 13 ~ 3, pa <= 17 ~ 1,
                              pa <= 27 ~ 0, pa <= 34 ~ -1, pa <= 45 ~ -3, TRUE ~ -5)
  )
fantasy_weekly <- bind_rows(skill_weekly, dst_weekly) %>%
  mutate(pts = round(pts, 2))
cat("   ", nrow(fantasy_weekly), "player-weeks scored\n")

# ── 7. SAVE EVERYTHING ──────────────────────────────────────────────────────
cat("\n7. Saving nflverse data...\n")

nflverse_data <- list(
  week_dates    = week_dates,
  player_ids    = player_ids,
  team_info     = team_info,
  oprk          = oprk,
  oprk_weekly   = oprk_weekly,
  fantasy_weekly = fantasy_weekly
)

saveRDS(nflverse_data, "data/nflverse_joined.rds")
cat("   Saved to data/nflverse_joined.rds\n")
cat("\n════════════════════════════════════════════════════════════\n")
cat("Done! nflverse data ready for joining.\n")
cat("════════════════════════════════════════════════════════════\n")
