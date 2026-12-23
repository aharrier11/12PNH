# ══════════════════════════════════════════════════════════════════════════════
# R/draft_value.R — what every draft pick was worth, 2011 on
# Source after data_prep.R
#
# Points are the player's FULL season under league scoring (weeks 1 through the
# fantasy championship), no matter who started them or whether anyone did.
#
# Expected points: for each position, a smooth curve of what players drafted
# around that pick have gone on to score in our league's completed seasons.
# Value = actual minus expected. In the current season, expected points are scaled
# to the share of the season played.
#
# Points over replacement (POR) puts positions on one scale: points above the
# best player who would typically NOT be starting in a 12-team league.
# ══════════════════════════════════════════════════════════════════════════════

fw <- nfl$fantasy_weekly
season_weeks <- sched %>% summarise(last_wk = max(week), full = first(reg_end) + 3L, .by = season)

fp_season <- fw %>%
  inner_join(season_weeks, by = "season") %>%
  filter(week <= last_wk) %>%
  summarise(total = sum(pts), games = n(), .by = c(season, gsis_id, player, npos))

# "Starter" cutoffs in a 12-team league. Two flex spots since 2019 (one before)
# go mostly to RB and WR.
STARTERS <- c(QB = 12, RB = 30, WR = 36, TE = 12, K = 12, DST = 12)

clean_name <- function(x) gsub("[^a-z]", "", gsub(" (jr|sr|ii|iii|iv|v)\\.?$", "", tolower(x)))

picks <- d$draft %>%
  filter(pos %in% names(STARTERS)) %>%
  left_join(owner_map, by = "franchise_id") %>%
  mutate(
    team = recode(team, KCC = "KC", NEP = "NE", GBP = "GB", TBB = "TB", SFO = "SF",
                  NOS = "NO", JAC = "JAX", LAR = "LA", OAK = "LV"),
    espn = as.character(player_id)
  ) %>%
  left_join(nfl$player_ids %>% select(espn = espn_id, gsis_id, headshot_url), by = "espn") %>%
  mutate(gsis_id = if_else(pos == "DST", paste0("DST_", team), gsis_id))

# A few older players have no ESPN id on file: match those by name and position
by_name <- fp_season %>% transmute(season, key = clean_name(player), pos = npos, alt = gsis_id) %>%
  distinct(season, key, pos, .keep_all = TRUE)
picks <- picks %>%
  mutate(key = clean_name(player_name)) %>%
  left_join(by_name, by = c("season", "key", "pos")) %>%
  mutate(gsis_id = coalesce(gsis_id, alt)) %>%
  left_join(fp_season %>% select(season, gsis_id, total, games), by = c("season", "gsis_id")) %>%
  left_join(nfl$team_info %>% select(team = team_abbr, logo = team_logo_espn), by = "team") %>%
  mutate(
    img = if_else(pos == "DST", logo, headshot_url),
    # Drafted but never played that season (injured, cut, retired) is a real zero
    total = coalesce(total, 0), games = coalesce(games, 0L)
  )

# Final position rank among every NFL player at the position, drafted or not
ranks <- fp_season %>%
  mutate(rk = rank(-total, ties.method = "min"), .by = c(season, npos)) %>%
  select(season, npos, total, rk)
finish_rank <- function(s, p, v) {
  x <- ranks$total[ranks$season == s & ranks$npos == p]
  vapply(v, function(q) 1L + sum(x > q + 1e-9), 0L)
}
replacement <- ranks %>%
  filter(rk == STARTERS[npos] + 1) %>%
  summarise(repl = first(total), .by = c(season, npos))
# ties can skip the exact rank
replacement <- expand_grid(season = seasons_covered, npos = names(STARTERS)) %>%
  rowwise() %>%
  mutate(repl = sort(ranks$total[ranks$season == season & ranks$npos == npos], decreasing = TRUE)[STARTERS[npos] + 1]) %>%
  ungroup()

picks <- picks %>%
  group_by(season, pos) %>%
  mutate(draft_rk = rank(overall, ties.method = "first"),
         final_rk = finish_rank(first(season), first(pos), total)) %>%
  ungroup() %>%
  left_join(replacement, by = c("season", "pos" = "npos")) %>%
  left_join(season_weeks, by = "season") %>%
  left_join(standings %>% select(season, franchise_id, season_final), by = c("season", "franchise_id")) %>%
  mutate(share = last_wk / full, por = total - repl, hit = final_rk <= STARTERS[pos])

# ── Expected points by pick, per position ────────────────────────────────────
fit_curve <- function(df, y) {
  x <- log(df$overall)
  grid <- seq_len(192)
  if (nrow(df) < 40) return(rep(mean(df[[y]]), 192))
  m <- loess(df[[y]] ~ x, span = 0.9, degree = 1, control = loess.control(surface = "direct"))
  p <- predict(m, log(pmin(pmax(grid, min(df$overall)), max(df$overall))))
  # Later picks should never be expected to beat earlier ones
  rev(isoreg(rev(p))$yf)
}
done <- picks %>% filter(season_final)
curves <- bind_rows(lapply(names(STARTERS), function(p) {
  df <- done %>% filter(pos == p)
  tibble(pos = p, overall = 1:192, exp_pts = fit_curve(df, "total"), exp_por = fit_curve(df, "por"),
         lo = min(df$overall), hi = max(df$overall))
}))

picks <- picks %>%
  left_join(curves %>% select(pos, overall, exp_pts, exp_por), by = c("pos", "overall")) %>%
  mutate(
    exp_pts = exp_pts * share, exp_por = exp_por * share,
    value = total - exp_pts,
    beat = value > 0
  )

# ── Weekly points by lineup slot, per team-season (2018+) ────────────────────
slot_ppg <- active_starters %>%
  left_join(season_weeks, by = "season") %>%
  mutate(slot = if_else(lineup_slot == "RB/WR/TE", "FLEX", lineup_slot)) %>%
  summarise(pts = sum(player_score), wks = n_distinct(week), .by = c(season, owner, slot)) %>%
  mutate(ppg = pts / max(wks), .by = c(season, owner)) %>%
  select(season, owner, slot, ppg)
team_out <- slot_ppg %>%
  pivot_wider(names_from = slot, values_from = ppg, values_fill = 0) %>%
  left_join(season_records %>% select(season, owner, wins, team_ppg = avg_pf), by = c("season", "owner")) %>%
  left_join(slot_ppg %>% filter(slot != "FLEX") %>% summarise(.by = c(season, owner)), by = c("season", "owner"))

early_counts <- expand_grid(season = seasons_covered, thru = 1:12, pos = c("QB", "RB", "WR", "TE")) %>%
  inner_join(picks %>% distinct(season, owner), by = "season", relationship = "many-to-many") %>%
  left_join(
    picks %>% select(season, owner, pos, round) %>%
      cross_join(tibble(thru = 1:12)) %>% filter(round <= thru) %>%
      count(season, owner, pos, thru, name = "n"),
    by = c("season", "owner", "pos", "thru")) %>%
  mutate(n = replace_na(n, 0L))

# ── Ripple effect: one more early pick at a position vs each lineup spot ─────
# Compared within the same season, two-flex years only (2019+).
RIPPLE_OUT <- c("QB", "RB", "WR", "TE", "FLEX", "team_ppg", "wins")
ripple <- early_counts %>%
  filter(season >= 2019) %>%
  inner_join(team_out %>% select(season, owner, all_of(RIPPLE_OUT)) %>%
               rename_with(~paste0("o_", .x), all_of(RIPPLE_OUT)), by = c("season", "owner")) %>%
  pivot_longer(starts_with("o_"), names_to = "out", names_prefix = "o_", values_to = "y") %>%
  mutate(x = n - mean(n), yy = y - mean(y), .by = c(season, thru, pos, out)) %>%
  summarise(
    slope = if (sum(x^2) > 0) sum(x * yy) / sum(x^2) else NA_real_,
    se = if (sum(x^2) > 0) sqrt(sum((yy - slope * x)^2) / (n() - n_distinct(season) - 1) / sum(x^2)) else NA_real_,
    n_teams = n(), spread = sd(n), .by = c(thru, pos, out)
  ) %>%
  mutate(clear = !is.na(slope) & se > 0 & abs(slope / se) >= 2)

# ── QB / TE runs: 2+ taken in one round ──────────────────────────────────────
runs <- picks %>%
  filter(pos %in% c("QB", "TE"), round <= 12) %>%
  summarise(size = n(), run_por = mean(por / share), run_pts = mean(total / share),
            players = paste(player_name, collapse = ", "), .by = c(season, season_final, round, pos)) %>%
  left_join(
    picks %>% filter(pos %in% c("RB", "WR")) %>%
      summarise(alt_por = mean(por / share), alt_n = n(), .by = c(season, round)),
    by = c("season", "round")) %>%
  mutate(cost = alt_por - run_por)
# Waiting: the first QB/TE taken after the run's round
runs <- runs %>%
  rowwise() %>%
  mutate(
    next_i = list(which(picks$season == season & picks$pos == pos & picks$round > round)),
    next_player = if (length(next_i)) picks$player_name[next_i[which.min(picks$overall[next_i])]] else NA_character_,
    next_round  = if (length(next_i)) picks$round[next_i[which.min(picks$overall[next_i])]] else NA_integer_,
    next_por    = if (length(next_i)) mean((picks$por / picks$share)[head(next_i[order(picks$overall[next_i])], 2)]) else NA_real_
  ) %>%
  ungroup() %>% select(-next_i)
