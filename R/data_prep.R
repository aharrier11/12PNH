# ══════════════════════════════════════════════════════════════════════════════
# Shared data prep — sourced by each .qmd page
# Updated: nflverse joins for real dates, headshots, logos, OPRK
# ══════════════════════════════════════════════════════════════════════════════

library(dplyr)
library(tidyr)
library(jsonlite)

d <- readRDS("data/all_seasons_combined.rds")

# One old team name doesn't suit the site; show it shortened. The archive file
# itself is left as ESPN had it.
clean_names <- function(x) sub("^1pimp 11hoes$", "1p 11h", x)
for (tbl in c("franchises", "standings", "starters", "rosters", "draft")) {
  if ("franchise_name" %in% names(d[[tbl]])) {
    d[[tbl]]$franchise_name <- clean_names(d[[tbl]]$franchise_name)
  }
}

# ── Load nflverse data if available ──────────────────────────────────────────
nfl <- if (file.exists("data/nflverse_joined.rds")) {
  readRDS("data/nflverse_joined.rds")
} else {
  warning("data/nflverse_joined.rds not found — run R/nflverse_data.R first")
  NULL
}

# Use the small photo copies made by R/headshots.R where we have them
small_photo <- function(url) {
  local <- file.path("headshots", paste0(tools::file_path_sans_ext(basename(as.character(url))), ".webp"))
  if_else(!is.na(url) & file.exists(local), local, url)
}
if (!is.null(nfl)) {
  nfl$player_ids$headshot_url  <- small_photo(nfl$player_ids$headshot_url)
  nfl$team_info$team_logo_espn <- small_photo(nfl$team_info$team_logo_espn)
}

# ── Owner mapping ────────────────────────────────────────────────────────────
source("R/names.R")
owner_map <- tibble(
  franchise_id = 1:12,
  owner = manager_names   # set in R/names.R
)

owners_list <- sort(owner_map$owner)

# ── Schedule with owners ─────────────────────────────────────────────────────
sched <- d$schedule %>%
  left_join(owner_map, by = "franchise_id") %>%
  left_join(owner_map %>% rename(opponent_id = franchise_id, opponent = owner),
            by = "opponent_id")

# Drop games with no score yet. Playoff byes have a score but no opponent, and
# ESPN data marks them "W"; label them BYE so they don't count as wins.
sched <- sched %>%
  filter(franchise_score > 0 | opponent_score > 0) %>%
  mutate(result = if_else(is.na(opponent_id), "BYE", result))

# Regular season cutoffs
sched <- sched %>%
  mutate(
    reg_end = if_else(season >= 2021, 14L, 13L),
    is_reg  = week <= reg_end,
    is_playoff = week > reg_end
  )

# ── JOIN REAL GAME DATES (from nflverse) ─────────────────────────────────────
# This replaces the old week-number approximation for months
if (!is.null(nfl) && !is.null(nfl$week_dates)) {
  sched <- sched %>%
    left_join(
      nfl$week_dates %>% select(season, week, gameday, month),
      by = c("season", "week")
    )
  message("Joined real game dates for month determination\n")
} else {
  # Fallback: week-number approximation (less accurate)
  sched <- sched %>%
    mutate(
      gameday = NA_Date_,
      month = case_when(
        week <= 4  ~ "Sep",
        week <= 8  ~ "Oct",
        week <= 12 ~ "Nov",
        TRUE       ~ "Dec+"
      )
    )
  message("Using week-number approximation for months (no nflverse data)\n")
}

# ── n_teams per week (handle playoff weeks with fewer teams) ─────────────────
# CRITICAL FIX: In playoff weeks, not all 12 teams play (byes exist).
# Count only teams that actually played that week.
sched <- sched %>%
  mutate(
    n_teams = n(),
    .by = c(season, week)
  )

# Weekly rank and expected wins
sched <- sched %>%
  mutate(
    week_rank    = rank(-franchise_score, ties.method = "average"),
    expected_win = (n_teams - week_rank) / (n_teams - 1),
    actual_win   = case_when(result == "W" ~ 1, result == "T" ~ 0.5, TRUE ~ 0),
    margin       = franchise_score - opponent_score,
    .by = c(season, week)
  )

# Weekly median and mean
sched <- sched %>%
  mutate(
    weekly_median = median(franchise_score),
    weekly_mean   = mean(franchise_score),
    .by = c(season, week)
  ) %>%
  mutate(
    vs_median = franchise_score - weekly_median,
    vs_mean   = franchise_score - weekly_mean
  )

# ── Franchise names by season ────────────────────────────────────────────────
franchise_names <- d$franchises %>%
  select(franchise_id, franchise_name, season) %>%
  left_join(owner_map, by = "franchise_id")

# ── Standings with owners ────────────────────────────────────────────────────
standings <- d$standings %>%
  left_join(owner_map, by = "franchise_id") %>%
  # ESPN only fills in final ranks once the season is over. Until then, leave
  # rank and playoff status blank so nobody is credited early.
  mutate(
    season_final = all(!is.na(league_rank) & league_rank >= 1) &
                   n_distinct(league_rank) == n(),
    .by = season
  ) %>%
  mutate(league_rank = if_else(season_final, league_rank, NA_integer_)) %>%
  # Top 6 by record, then points, make the playoffs. That rule matches ESPN's
  # final bracket in every season since 2011. Blank until the regular season ends.
  left_join(
    sched %>% summarise(reg_done = max(week) >= first(reg_end), .by = season),
    by = "season"
  ) %>%
  arrange(season, desc(h2h_wins + 0.5 * h2h_ties), desc(points_for)) %>%
  mutate(seed = row_number(), .by = season) %>%
  mutate(made_playoffs = if_else(reg_done, seed <= 6, NA))

seasons_covered <- sort(unique(sched$season))
latest_season   <- max(seasons_covered)

# ── Championship history ─────────────────────────────────────────────────────
champions <- standings %>%
  filter(league_rank == 1) %>%
  left_join(
    d$franchises %>% select(franchise_id, fran_name = franchise_name, season),
    by = c("franchise_id", "season")
  ) %>%
  mutate(team_name = coalesce(fran_name, franchise_name)) %>%
  select(season, owner, team_name, h2h_wins, h2h_losses, points_for) %>%
  arrange(season)

title_counts <- champions %>% count(owner, name = "titles") %>% arrange(desc(titles))

# ── Sacko history (12th place) ───────────────────────────────────────────────
sackos <- standings %>%
  filter(league_rank == 12) %>%
  left_join(
    d$franchises %>% select(franchise_id, fran_name = franchise_name, season),
    by = c("franchise_id", "season")
  ) %>%
  mutate(team_name = coalesce(fran_name, franchise_name)) %>%
  select(season, owner, team_name, h2h_wins, h2h_losses, points_for) %>%
  arrange(season)

sacko_counts <- sackos %>% count(owner, name = "sackos") %>% arrange(desc(sackos))

# ══════════════════════════════════════════════════════════════════════════════
# ALL-TIME RECORDS (Regular Season Only)
# ══════════════════════════════════════════════════════════════════════════════

alltime_records <- sched %>%
  filter(is_reg) %>%
  summarise(
    wins    = sum(result == "W"),
    losses  = sum(result == "L"),
    ties    = sum(result == "T"),
    games   = n(),
    pf      = round(sum(franchise_score), 1),
    pa      = round(sum(opponent_score), 1),
    avg_pf  = round(mean(franchise_score), 1),
    avg_pa  = round(mean(opponent_score), 1),
    avg_margin = round(mean(margin), 1),
    total_expected_wins = round(sum(expected_win), 1),
    total_actual_wins   = sum(actual_win),
    .by = owner
  ) %>%
  mutate(
    win_pct = round((wins + 0.5 * ties) / games, 3),
    woe     = round(total_actual_wins - total_expected_wins, 1)
  ) %>%
  arrange(desc(win_pct))

# Join title and sacko counts into alltime_records (managers.qmd needs these)
alltime_records <- alltime_records %>%
  left_join(title_counts, by = "owner") %>%
  left_join(sacko_counts, by = "owner") %>%
  mutate(titles = replace_na(titles, 0L),
         sackos = replace_na(sackos, 0L))

# ── Playoff berths ───────────────────────────────────────────────────────────
playoff_berths <- standings %>%
  filter(reg_done) %>%
  summarise(
    berths  = sum(made_playoffs),
    seasons = n(),
    .by = owner
  ) %>%
  mutate(berth_pct = round(berths / seasons, 3)) %>%
  arrange(desc(berth_pct))

# ══════════════════════════════════════════════════════════════════════════════
# PLAYOFF / POSTSEASON RECORDS — FIXED for bye weeks
# ══════════════════════════════════════════════════════════════════════════════
# Key insight: In playoff weeks, only teams that PLAY appear in the schedule.
# Teams with byes (1st/2nd seed) don't have rows for bye weeks.
# So their playoff records should only count games they actually played.

# Overall postseason record (all teams in weeks past reg_end)
postseason_records <- sched %>%
  filter(is_playoff, result != "BYE") %>%
  summarise(
    p_wins   = sum(result == "W"),
    p_losses = sum(result == "L"),
    p_ties   = sum(result == "T"),
    p_games  = n(),
    .by = owner
  ) %>%
  mutate(p_win_pct = round(p_wins / p_games, 3)) %>%
  arrange(desc(p_win_pct))

# Ensure all owners are present even if 0 playoff games
postseason_records <- owner_map %>%
  select(owner) %>%
  left_join(postseason_records, by = "owner") %>%
  mutate(across(c(p_wins, p_losses, p_ties, p_games), ~replace_na(.x, 0L)),
         p_win_pct = if_else(p_games > 0, round(p_wins / p_games, 3), NA_real_))

# "Playoff" record: postseason games for teams that finished 1-6
playoff_records <- sched %>%
  filter(is_playoff, result != "BYE") %>%
  left_join(standings %>% select(season, franchise_id, made_playoffs),
            by = c("season", "franchise_id")) %>%
  filter(made_playoffs) %>%
  summarise(
    p_wins = sum(result == "W"), p_losses = sum(result == "L"), p_ties = sum(result == "T"),
    p_games = n(), .by = owner
  ) %>%
  mutate(p_win_pct = round(p_wins / p_games, 3)) %>%
  arrange(desc(p_win_pct))

# Ensure all owners present
playoff_records <- owner_map %>%
  select(owner) %>%
  left_join(playoff_records, by = "owner") %>%
  mutate(across(c(p_wins, p_losses, p_ties, p_games), ~replace_na(.x, 0L)),
         p_win_pct = if_else(p_games > 0, round(p_wins / p_games, 3), NA_real_))

# "Sacko" record: postseason games for teams that finished 7-12
sacko_records <- sched %>%
  filter(is_playoff, result != "BYE") %>%
  left_join(standings %>% select(season, franchise_id, made_playoffs),
            by = c("season", "franchise_id")) %>%
  filter(!made_playoffs) %>%
  summarise(
    s_wins = sum(result == "W"), s_losses = sum(result == "L"), s_ties = sum(result == "T"),
    s_games = n(), .by = owner
  ) %>%
  mutate(s_win_pct = round(s_wins / s_games, 3)) %>%
  arrange(desc(s_win_pct))

sacko_records <- owner_map %>%
  select(owner) %>%
  left_join(sacko_records, by = "owner") %>%
  mutate(across(c(s_wins, s_losses, s_ties, s_games), ~replace_na(.x, 0L)),
         s_win_pct = if_else(s_games > 0, round(s_wins / s_games, 3), NA_real_))

# ── Winner's bracket elimination games ───────────────────────────────────────
# Round 1 between playoff teams, then only games between teams that haven't lost
# yet. Third-place and consolation games never count.
sched$is_elim <- FALSE
for (yr in seasons_covered) {
  alive <- standings$franchise_id[standings$season == yr & standings$made_playoffs %in% TRUE]
  for (wk in sort(unique(sched$week[sched$season == yr & sched$is_playoff]))) {
    g <- which(sched$season == yr & sched$week == wk &
                 sched$franchise_id %in% alive & sched$opponent_id %in% alive)
    sched$is_elim[g] <- TRUE
    alive <- setdiff(alive, sched$franchise_id[g][sched$result[g] == "L"])
  }
}

elim_records <- owner_map %>%
  select(owner) %>%
  left_join(
    sched %>%
      filter(is_elim) %>%
      summarise(e_wins = sum(result == "W"), e_losses = sum(result == "L"), e_ties = sum(result == "T"),
                e_games = n(), .by = owner),
    by = "owner"
  ) %>%
  mutate(across(c(e_wins, e_losses, e_ties, e_games), ~replace_na(.x, 0L)),
         e_win_pct = if_else(e_games > 0, round((e_wins + 0.5 * e_ties) / e_games, 3), NA_real_))

# ── Records with the postseason included ─────────────────────────────────────
# Points per game counts playoff bye weeks too: the team still set a scoring lineup.
full_records <- sched %>%
  summarise(
    wins = sum(result == "W"), losses = sum(result == "L"), ties = sum(result == "T"),
    ppg      = round(mean(franchise_score), 1),
    reg_ppg  = round(mean(franchise_score[is_reg]), 1),
    post_ppg = round(mean(franchise_score[is_playoff]), 1),
    opp_ppg  = round(mean(opponent_score[result != "BYE"]), 1),
    weeks    = n(),
    .by = owner
  ) %>%
  mutate(games = wins + losses + ties,
         win_pct = round((wins + 0.5 * ties) / games, 3))

# ── Weekly high and low scores ───────────────────────────────────────────────
weekly_extremes <- sched %>%
  filter(is_reg) %>%
  mutate(is_high = franchise_score == max(franchise_score),
         is_low  = franchise_score == min(franchise_score),
         .by = c(season, week))
weekly_high_low <- weekly_extremes %>%
  summarise(highs = sum(is_high), lows = sum(is_low), .by = c(owner, season))

# ══════════════════════════════════════════════════════════════════════════════
# MONTHLY RECORDS — Including Postseason for Dec+
# ══════════════════════════════════════════════════════════════════════════════

monthly_records <- sched %>%
  # Include ALL games (reg + postseason) — month already set from real dates
  filter(result != "BYE") %>%
  summarise(
    wins    = sum(result == "W"),
    losses  = sum(result == "L"),
    ties    = sum(result == "T"),
    games   = n(),
    .by = c(owner, month)
  ) %>%
  mutate(
    win_pct = if_else(games > 0, round((wins + 0.5 * ties) / games, 3), NA_real_),
    record  = paste0(wins, "-", losses, if_else(ties > 0, paste0("-", ties), ""))
  )

# Ensure every owner has every month
all_owner_months <- expand_grid(owner = owners_list, month = c("Sep", "Oct", "Nov", "Dec+"))
monthly_records <- all_owner_months %>%
  left_join(monthly_records, by = c("owner", "month")) %>%
  mutate(
    across(c(wins, losses, ties, games), ~replace_na(.x, 0L)),
    win_pct = if_else(games > 0, round((wins + 0.5 * ties) / games, 3), NA_real_),
    record  = if_else(games > 0, paste0(wins, "-", losses, if_else(ties > 0, paste0("-", ties), "")), "---")
  )

# ══════════════════════════════════════════════════════════════════════════════
# POINTS ABOVE MEAN / MEDIAN (for plots)
# ══════════════════════════════════════════════════════════════════════════════

# By season
pts_above_by_season <- sched %>%
  filter(is_reg) %>%
  summarise(
    avg_vs_median = round(mean(vs_median), 2),
    avg_vs_mean   = round(mean(vs_mean), 2),
    weeks_above_median = sum(vs_median > 0),
    weeks_below_median = sum(vs_median < 0),
    weeks_above_mean   = sum(vs_mean > 0),
    weeks_below_mean   = sum(vs_mean < 0),
    games = n(),
    .by = c(owner, season)
  ) %>%
  left_join(franchise_names %>% select(owner, season, franchise_name),
            by = c("owner", "season"))

# Overall
pts_above_overall <- sched %>%
  filter(is_reg) %>%
  summarise(
    avg_vs_median = round(mean(vs_median), 2),
    avg_vs_mean   = round(mean(vs_mean), 2),
    total_above_median = sum(vs_median > 0),
    total_below_median = sum(vs_median < 0),
    total_above_mean   = sum(vs_mean > 0),
    total_below_mean   = sum(vs_mean < 0),
    pct_above_median   = round(sum(vs_median > 0) / n() * 100, 1),
    pct_above_mean     = round(sum(vs_mean > 0) / n() * 100, 1),
    games = n(),
    .by = owner
  )

# ══════════════════════════════════════════════════════════════════════════════
# SEASON POINTS SCATTER (PF vs PA, colored by outcome)
# ══════════════════════════════════════════════════════════════════════════════

season_scatter <- standings %>%
  left_join(
    d$franchises %>% select(franchise_id, fran_name = franchise_name, season),
    by = c("franchise_id", "season")
  ) %>%
  mutate(
    team_name = coalesce(fran_name, franchise_name),
    is_champion = season %in% champions$season & 
                  owner %in% champions$owner &
                  paste(season, owner) %in% paste(champions$season, champions$owner),
    is_sacko = season %in% sackos$season & 
               owner %in% sackos$owner &
               paste(season, owner) %in% paste(sackos$season, sackos$owner),
    point_color = case_when(
      is_champion ~ "gold",
      is_sacko    ~ "red",
      made_playoffs ~ "green",
      TRUE         ~ "gray"
    ),
    point_label = case_when(
      is_champion ~ "Champion",
      is_sacko    ~ "Sacko",
      made_playoffs ~ "Playoffs",
      is.na(made_playoffs) ~ "In progress",
      TRUE         ~ "Missed"
    )
  ) %>%
  select(season, owner, team_name, points_for, points_against,
         league_rank, made_playoffs, is_champion, is_sacko,
         point_color, point_label)

# ══════════════════════════════════════════════════════════════════════════════
# WINS OVER EXPECTED — by season
# ══════════════════════════════════════════════════════════════════════════════

woe_by_season <- sched %>%
  filter(is_reg) %>%
  summarise(
    actual_w   = sum(actual_win),
    expected_w = round(sum(expected_win), 1),
    woe        = round(sum(actual_win) - sum(expected_win), 1),
    .by = c(owner, season)
  ) %>%
  left_join(franchise_names %>% select(owner, season, franchise_name),
            by = c("owner", "season"))

# WOE overall (alias for index.qmd and managers.qmd compatibility)
woe_alltime <- alltime_records %>%
  select(owner, woe, actual_w = total_actual_wins, expected_w = total_expected_wins)

# ══════════════════════════════════════════════════════════════════════════════
# SEASON RECORDS (for managers.qmd season-by-season table)
# ══════════════════════════════════════════════════════════════════════════════

season_records <- sched %>%
  filter(is_reg) %>%
  summarise(
    wins    = sum(result == "W"),
    losses  = sum(result == "L"),
    ties    = sum(result == "T"),
    games   = n(),
    avg_pf  = round(mean(franchise_score), 1),
    avg_pa  = round(mean(opponent_score), 1),
    margin  = round(mean(margin), 1),
    std_dev = round(sd(franchise_score), 1),
    .by = c(owner, season)
  ) %>%
  left_join(woe_by_season %>% select(owner, season, woe),
            by = c("owner", "season")) %>%
  left_join(standings %>% select(season, owner, league_rank, made_playoffs, seed),
            by = c("owner", "season")) %>%
  left_join(franchise_names %>% select(owner, season, franchise_name),
            by = c("owner", "season"))

# ══════════════════════════════════════════════════════════════════════════════
# CLOSE GAMES / HARD LUCK / LUCKY WINS
# ══════════════════════════════════════════════════════════════════════════════

close_wins_df <- sched %>%
  filter(is_reg, result == "W", abs(margin) <= 12) %>%
  count(owner, name = "close_wins")

close_losses_df <- sched %>%
  filter(is_reg, result == "L", abs(margin) <= 12) %>%
  count(owner, name = "close_losses")

# Combined close_games object (managers.qmd expects this)
close_games <- owner_map %>%
  select(owner) %>%
  left_join(close_wins_df, by = "owner") %>%
  left_join(close_losses_df, by = "owner") %>%
  mutate(
    close_wins   = replace_na(close_wins, 0L),
    close_losses = replace_na(close_losses, 0L),
    close_games  = close_wins + close_losses,
    close_win_pct = if_else(close_games > 0, round(close_wins / close_games, 3), NA_real_)
  )

hard_luck <- sched %>%
  filter(is_reg, result == "L", franchise_score >= 140) %>%
  count(owner, name = "losses_140plus")

lucky_wins <- sched %>%
  filter(is_reg, result == "W", franchise_score < 120) %>%
  count(owner, name = "wins_under_120")

# Ensure all owners present
hard_luck    <- owner_map %>% select(owner) %>% left_join(hard_luck, by = "owner") %>% mutate(losses_140plus = replace_na(losses_140plus, 0L))
lucky_wins   <- owner_map %>% select(owner) %>% left_join(lucky_wins, by = "owner") %>% mutate(wins_under_120 = replace_na(wins_under_120, 0L))

# ══════════════════════════════════════════════════════════════════════════════
# SCORING CONSISTENCY
# ══════════════════════════════════════════════════════════════════════════════

consistency <- sched %>%
  filter(is_reg) %>%
  summarise(
    avg_score = round(mean(franchise_score), 1),
    std_dev   = round(sd(franchise_score), 1),
    variance  = round(var(franchise_score), 1),
    cv        = round(sd(franchise_score) / mean(franchise_score) * 100, 1),
    .by = owner
  ) %>%
  arrange(std_dev)

consistency_by_season <- sched %>%
  filter(is_reg) %>%
  summarise(
    avg_score = round(mean(franchise_score), 1),
    std_dev   = round(sd(franchise_score), 1),
    cv        = round(sd(franchise_score) / mean(franchise_score) * 100, 1),
    .by = c(owner, season)
  ) %>%
  left_join(franchise_names %>% select(owner, season, franchise_name),
            by = c("owner", "season"))

# ══════════════════════════════════════════════════════════════════════════════
# HEAD-TO-HEAD RECORDS
# ══════════════════════════════════════════════════════════════════════════════

h2h <- sched %>%
  filter(!is.na(opponent)) %>%
  summarise(
    wins   = sum(result == "W"),
    losses = sum(result == "L"),
    ties   = sum(result == "T"),
    games  = n(),
    avg_pf = round(mean(franchise_score), 1),
    avg_pa = round(mean(opponent_score), 1),
    avg_margin = round(mean(margin), 1),
    .by = c(owner, opponent)
  ) %>%
  mutate(win_pct = round((wins + 0.5 * ties) / games, 3))

# ══════════════════════════════════════════════════════════════════════════════
# STARTERS DATA (2018+) WITH NFLVERSE JOINS
# ══════════════════════════════════════════════════════════════════════════════

if (!is.null(d$starters)) {
  starters <- d$starters %>%
    left_join(owner_map, by = "franchise_id") %>%
    # ESPN data and nflverse use different codes for these teams
    mutate(team = recode(team, KCC = "KC", NEP = "NE", GBP = "GB", TBB = "TB",
                         SFO = "SF", NOS = "NO", JAC = "JAX", LAR = "LA",
                         OAK = "LV"))

  # Join nflverse player IDs for headshots and GSIS IDs
  if (!is.null(nfl) && !is.null(nfl$player_ids)) {
    starters <- starters %>%
      mutate(player_id_chr = as.character(player_id)) %>%
      left_join(
        nfl$player_ids %>% select(espn_id, gsis_id, headshot_url, college,
                                   birth_date, draft_club, draft_number),
        by = c("player_id_chr" = "espn_id")
      )
    message("Joined", sum(!is.na(starters$gsis_id)), "of", nrow(starters), 
        "starter rows with nflverse IDs\n")
  }

  active_starters <- starters %>%
    filter(!lineup_slot %in% c("BE", "IR"))

  # Favorite players by position
  fav_players <- active_starters %>%
    summarise(
      starts    = n(),
      avg_pts   = round(mean(player_score, na.rm = TRUE), 1),
      total_pts = round(sum(player_score, na.rm = TRUE), 1),
      .by = c(owner, player_name, pos, team)
    )

  # Add headshot URL to fav_players
  if ("headshot_url" %in% names(active_starters)) {
    player_headshots <- active_starters %>%
      filter(!is.na(headshot_url)) %>%
      distinct(player_name, headshot_url, gsis_id) %>%
      group_by(player_name) %>%
      slice_tail(n = 1) %>%
      ungroup()
    
    fav_players <- fav_players %>%
      left_join(player_headshots, by = "player_name")
  }

  # D/ST have no headshot, so use the team logo
  if (!is.null(nfl) && !is.null(nfl$team_info)) {
    fav_players <- fav_players %>%
      left_join(nfl$team_info %>% select(team = team_abbr, logo = team_logo_espn), by = "team") %>%
      mutate(headshot_url = if_else(pos == "DST", logo, headshot_url)) %>%
      select(-logo)
  }

  # Top player per owner per position
  top_players <- fav_players %>%
    slice_max(starts, n = 1, by = c(owner, pos), with_ties = FALSE)

  # Favorite NFL teams
  fav_teams <- active_starters %>%
    summarise(
      starts  = n(),
      avg_pts = round(mean(player_score, na.rm = TRUE), 1),
      .by = c(owner, team)
    ) %>%
    slice_max(starts, n = 5, by = owner, with_ties = FALSE)

  # Join team logo URLs
  if (!is.null(nfl) && !is.null(nfl$team_info)) {
    fav_teams <- fav_teams %>%
      left_join(
        nfl$team_info %>% select(team_abbr, team_name, team_logo_espn, 
                                  team_color, team_color2),
        by = c("team" = "team_abbr")
      )
  }

  # Flex distribution (overall)
  flex_dist <- active_starters %>%
    filter(lineup_slot == "RB/WR/TE") %>%
    count(owner, pos) %>%
    mutate(pct = round(n / sum(n) * 100, 1), .by = owner)

  # Flex distribution by season
  flex_dist_by_season <- active_starters %>%
    filter(lineup_slot == "RB/WR/TE") %>%
    count(owner, season, pos) %>%
    mutate(pct = round(n / sum(n) * 100, 1), .by = c(owner, season)) %>%
    left_join(franchise_names %>% select(owner, season, franchise_name),
              by = c("owner", "season"))

  # Flex points by position
  flex_pts <- active_starters %>%
    filter(lineup_slot == "RB/WR/TE") %>%
    summarise(
      starts    = n(),
      avg_pts   = round(mean(player_score, na.rm = TRUE), 1),
      total_pts = round(sum(player_score, na.rm = TRUE), 1),
      .by = c(owner, pos)
    )

  flex_pts_by_season <- active_starters %>%
    filter(lineup_slot == "RB/WR/TE") %>%
    summarise(
      starts    = n(),
      avg_pts   = round(mean(player_score, na.rm = TRUE), 1),
      total_pts = round(sum(player_score, na.rm = TRUE), 1),
      .by = c(owner, season, pos)
    ) %>%
    left_join(franchise_names %>% select(owner, season, franchise_name),
              by = c("owner", "season"))

  # Position averages
  pos_avgs <- active_starters %>%
    filter(pos %in% c("QB", "RB", "WR", "TE", "K", "DST")) %>%
    summarise(avg_pts = round(mean(player_score, na.rm = TRUE), 1),
              .by = c(owner, pos))

  pos_avgs_by_season <- active_starters %>%
    filter(pos %in% c("QB", "RB", "WR", "TE", "K", "DST")) %>%
    summarise(
      avg_pts   = round(mean(player_score, na.rm = TRUE), 1),
      total_pts = round(sum(player_score, na.rm = TRUE), 1),
      starts    = n(),
      .by = c(owner, season, pos)
    ) %>%
    left_join(franchise_names %>% select(owner, season, franchise_name),
              by = c("owner", "season"))

  # Points vs projected
  pts_vs_proj <- active_starters %>%
    filter(!is.na(projected_score), projected_score > 0) %>%
    mutate(vs_proj = player_score - projected_score)

  pts_vs_proj_by_season <- pts_vs_proj %>%
    summarise(
      avg_vs_proj = round(mean(vs_proj, na.rm = TRUE), 2),
      .by = c(owner, season)
    )

  pts_vs_proj_by_pos <- pts_vs_proj %>%
    summarise(
      avg_vs_proj = round(mean(vs_proj, na.rm = TRUE), 2),
      .by = c(owner, pos)
    )

  # Aliases for managers.qmd JSON (pts_proj = by season, pts_proj_pos = by pos)
  pts_vs_proj_season <- pts_vs_proj_by_season
  pts_vs_proj_position <- pts_vs_proj_by_pos

  # Unique players
  unique_players <- active_starters %>%
    summarise(unique_total = n_distinct(player_name), .by = owner)

  unique_players_yr <- active_starters %>%
    summarise(unique = n_distinct(player_name), .by = c(owner, season))

  # ══════════════════════════════════════════════════════════════════════════
  # PLAYER PROFILE DATA (for players.qmd)
  # ══════════════════════════════════════════════════════════════════════════

  # Most points scored by a single player for each manager
  best_player_games <- active_starters %>%
    slice_max(player_score, n = 10, by = owner, with_ties = FALSE) %>%
    select(owner, player_name, pos, team, season, week, player_score, 
           projected_score, lineup_slot)

  # Boom/bust, consistency and streaming live in R/player_data.R

  # Player loyalty: players started by same manager across multiple seasons
  player_loyalty <- active_starters %>%
    summarise(
      seasons_rostered = n_distinct(season),
      total_starts     = n(),
      avg_pts          = round(mean(player_score, na.rm = TRUE), 1),
      .by = c(owner, player_name, pos)
    ) %>%
    filter(seasons_rostered >= 2) %>%
    arrange(owner, desc(seasons_rostered))
}

# ══════════════════════════════════════════════════════════════════════════════
# DRAFT DATA (for draft.qmd)
# ══════════════════════════════════════════════════════════════════════════════

if (!is.null(d$draft)) {
  draft <- d$draft %>%
    left_join(owner_map, by = "franchise_id")

  # Draft pick number (overall, combining round + pick)
  draft <- draft %>%
    mutate(
      overall_pick = overall
    )
}

# ══════════════════════════════════════════════════════════════════════════════
# NFL TEAMS BY MANAGER (for nfl_teams.qmd)
# ══════════════════════════════════════════════════════════════════════════════

if (!is.null(d$starters)) {
  # All NFL teams started by each manager
  nfl_team_usage <- active_starters %>%
    summarise(
      starts    = n(),
      avg_pts   = round(mean(player_score, na.rm = TRUE), 1),
      total_pts = round(sum(player_score, na.rm = TRUE), 1),
      unique_players = n_distinct(player_name),
      .by = c(owner, team)
    ) %>%
    arrange(owner, desc(starts))

  # Join team info for logos
  if (!is.null(nfl) && !is.null(nfl$team_info)) {
    nfl_team_usage <- nfl_team_usage %>%
      left_join(
        nfl$team_info %>% select(team_abbr, team_name, team_logo_espn,
                                  team_color, team_color2, team_conf, team_division),
        by = c("team" = "team_abbr")
      )
  }

  # Conference/division leanings
  if ("team_conf" %in% names(nfl_team_usage)) {
    conf_leanings <- nfl_team_usage %>%
      filter(!is.na(team_conf)) %>%
      summarise(
        starts = sum(starts),
        .by = c(owner, team_conf)
      ) %>%
      mutate(pct = round(starts / sum(starts) * 100, 1), .by = owner)

    div_leanings <- nfl_team_usage %>%
      filter(!is.na(team_division)) %>%
      summarise(
        starts = sum(starts),
        .by = c(owner, team_division)
      ) %>%
      mutate(pct = round(starts / sum(starts) * 100, 1), .by = owner) %>%
      arrange(owner, desc(starts))
  }

  # Team diversity index (unique NFL teams per manager)
  team_diversity <- nfl_team_usage %>%
    summarise(
      unique_teams = n_distinct(team),
      total_starts = sum(starts),
      .by = owner
    )
}

message("\n══════════════════════════════════════════════════════════════════\n")
message("Data prep complete.\n")
message("══════════════════════════════════════════════════════════════════\n")
