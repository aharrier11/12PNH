###############################################################################
# R/game_flow.R — Replay each fantasy matchup of the current season, play by play
#
# Uses the real clock time stamped on every NFL play to work out who was ahead
# at each moment, then counts how often the lead changed hands.
# Writes data/game_flow.rds. Run after update_data.R and nflverse_data.R.
#
# Each player's plays are scored with league rules. Anything not tied to one play
# (mostly 100-yard bonuses) is added when that player's NFL game ends, so every
# replay finishes on ESPN's exact final score.
###############################################################################

suppressMessages({library(dplyr); library(tidyr)})

d   <- readRDS("data/all_seasons_combined.rds")
nfl <- readRDS("data/nflverse_joined.rds")
yr  <- max(d$schedule$season)
z   <- function(x) coalesce(as.numeric(x), 0)

pbp <- nflreadr::load_pbp(yr) %>%
  filter(season_type == "REG") %>%
  mutate(t = as.POSIXct(time_of_day, format = "%Y-%m-%dT%H:%M:%OS", tz = "UTC")) %>%
  group_by(game_id) %>%
  arrange(play_id, .by_group = TRUE) %>%
  fill(t, .direction = "downup") %>%
  mutate(t = as.POSIXct(cummax(as.numeric(t)), tz = "UTC"), t_end = max(t)) %>%
  ungroup() %>%
  filter(!is.na(t))

ev <- function(df, id, pts) df %>%
  transmute(week, t, pid = {{ id }}, pts = {{ pts }}) %>%
  filter(!is.na(pid), pts != 0)

events <- bind_rows(
  ev(pbp, passer_player_id,   z(passing_yards) * 0.05 + 4 * z(pass_touchdown) - 2 * z(interception)),
  ev(pbp, rusher_player_id,   z(rushing_yards) * 0.1 + 6 * z(rush_touchdown)),
  ev(pbp, receiver_player_id, z(complete_pass) + z(receiving_yards) * 0.1 + 6 * z(pass_touchdown) * z(complete_pass)),
  ev(pbp, kicker_player_id,   case_when(field_goal_result == "made" ~ 3,
                                        field_goal_result %in% c("missed", "blocked") ~ -1,
                                        extra_point_result == "good" ~ 1,
                                        extra_point_result %in% c("failed", "blocked") ~ -1,
                                        TRUE ~ 0)),
  ev(pbp %>% filter(fumble_lost == 1), fumbled_1_player_id, -2),
  ev(pbp %>% mutate(dst = paste0("DST_", defteam)), dst,
     z(sack) + 2 * z(interception) + 2 * z(fumble_lost) + 2 * z(safety) +
       6 * (z(touchdown) == 1 & !is.na(td_team) & td_team == defteam))
)

# Two-point conversions
two <- pbp %>% filter(two_point_conv_result == "success")
events <- bind_rows(events, ev(two, passer_player_id, 2), ev(two, receiver_player_id, 2),
                    ev(two, rusher_player_id, 2))

# D/ST points allowed, live: a defense starts at 5 and drops as it gives up points
tier <- function(pa) case_when(pa <= 0 ~ 5, pa <= 6 ~ 4, pa <= 13 ~ 3, pa <= 17 ~ 1,
                               pa <= 27 ~ 0, pa <= 34 ~ -1, pa <= 45 ~ -3, TRUE ~ -5)
allowed <- function(team, score) pbp %>%
  transmute(game_id, week, t, dst = paste0("DST_", {{ team }}), pa = coalesce(as.numeric({{ score }}), 0)) %>%
  group_by(game_id) %>%
  mutate(pts = tier(pa) - lag(tier(pa), default = 0)) %>%
  ungroup() %>%
  ev(dst, pts)
events <- bind_rows(events, allowed(home_team, total_away_score), allowed(away_team, total_home_score))

game_end <- bind_rows(
  pbp %>% distinct(week, team = home_team, t_end),
  pbp %>% distinct(week, team = away_team, t_end)
)

fix_team <- function(x) recode(x, KCC = "KC", NEP = "NE", GBP = "GB", TBB = "TB", SFO = "SF",
                               NOS = "NO", JAC = "JAX", LAR = "LA", OAK = "LV")
lineups <- d$starters %>%
  filter(season == yr, !lineup_slot %in% c("BE", "IR")) %>%
  mutate(team = fix_team(team), espn = as.character(player_id)) %>%
  left_join(nfl$player_ids %>% select(espn = espn_id, gsis_id), by = "espn") %>%
  mutate(pid = if_else(pos == "DST", paste0("DST_", team), gsis_id)) %>%
  select(week, franchise_id, pid, player_name, pos, team, player_score)

played <- lineups %>%
  inner_join(events, by = c("week", "pid"), relationship = "many-to-many") %>%
  select(week, franchise_id, pid, t, pts)

leftover <- lineups %>%
  left_join(played %>% summarise(got = sum(pts), .by = c(week, franchise_id, pid)),
            by = c("week", "franchise_id", "pid")) %>%
  left_join(game_end, by = c("week", "team")) %>%
  mutate(pts = player_score - z(got)) %>%
  filter(abs(pts) > 0.001)
week_end <- game_end %>% summarise(we = max(t_end), .by = week)
leftover <- leftover %>%
  left_join(week_end, by = "week") %>%
  transmute(week, franchise_id, pid, t = coalesce(t_end, we), pts)

timeline <- bind_rows(played, leftover)

matchups <- d$schedule %>%
  filter(season == yr, !is.na(opponent_id), franchise_id < opponent_id,
         franchise_score > 0 | opponent_score > 0)

flow <- lapply(seq_len(nrow(matchups)), function(i) {
  m <- matchups[i, ]
  x <- timeline %>%
    filter(week == m$week, franchise_id %in% c(m$franchise_id, m$opponent_id)) %>%
    mutate(s = if_else(franchise_id == m$franchise_id, pts, -pts)) %>%
    summarise(s = sum(s), .by = t) %>%
    arrange(t) %>%
    mutate(margin = round(cumsum(s), 2))
  lead <- sign(x$margin); nz <- lead != 0
  l <- lead[nz]; tt <- x$t[nz]; flips <- which(diff(l) != 0) + 1
  # Thin the line to about 150 points for the chart, always keeping the flips
  keep <- sort(unique(c(1, round(seq(1, nrow(x), length.out = 150)), nrow(x),
                        match(tt[flips], x$t))))
  winner_sign <- sign(m$franchise_score - m$opponent_score)
  list(
    summary = tibble(
      week = m$week, a_id = m$franchise_id, b_id = m$opponent_id,
      a_score = m$franchise_score, b_score = m$opponent_score,
      lead_changes = length(flips),
      last_flip = if (length(flips)) tail(tt[flips], 1) else as.POSIXct(NA, tz = "UTC"),
      comeback = if (winner_sign == 0) 0 else max(0, -min(x$margin * winner_sign)),
      replay_error = abs(tail(x$margin, 1) - (m$franchise_score - m$opponent_score))
    ),
    line = x[keep, ] %>% transmute(week = m$week, a_id = m$franchise_id, t = as.numeric(t), margin)
  )
})

out <- list(season = yr, summary = bind_rows(lapply(flow, `[[`, "summary")),
            lines = bind_rows(lapply(flow, `[[`, "line")))
saveRDS(out, "data/game_flow.rds")
cat("Replayed", nrow(out$summary), "matchups. Largest replay error:",
    round(max(out$summary$replay_error), 2), "points\n")
