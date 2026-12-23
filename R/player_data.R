# ══════════════════════════════════════════════════════════════════════════════
# R/player_data.R — player tables for the Player Profiles page (2018+)
# Source after data_prep.R
# ══════════════════════════════════════════════════════════════════════════════

fw <- nfl$fantasy_weekly
team_logos <- nfl$team_info %>% select(team = team_abbr, logo = team_logo_espn)

# Every rostered player-week, with a picture (team logo for D/ST) and a stable id
pw <- starters %>%
  left_join(team_logos, by = "team") %>%
  mutate(
    pid = as.character(player_id),
    img = if_else(pos == "DST", logo, headshot_url),
    started = !lineup_slot %in% c("BE", "IR")
  ) %>%
  filter(pos %in% c("QB", "RB", "WR", "TE", "K", "DST"))

# ── Boom / bust lines ────────────────────────────────────────────────────────
# For each position, take every rostered player ESPN projected for about the same
# score and see what they actually did. Boom = top quarter of those outcomes,
# bust = bottom quarter. So the bar rises with the projection and differs by position.
BIN <- 2; MIN_BIN <- 100
bb_base <- pw %>%
  filter(!is.na(projected_score), projected_score >= 3, lineup_slot != "IR",
         !(player_score == 0 & projected_score < 5)) %>%
  mutate(bin = floor(projected_score / BIN) * BIN)

bb_lines <- bb_base %>%
  count(pos, bin) %>%
  arrange(pos, bin) %>%
  group_by(pos) %>%
  group_modify(~{
    # Merge thin bins at either end into the nearest bin with enough history
    ok <- .x$bin[.x$n >= MIN_BIN]
    if (!length(ok)) ok <- .x$bin[which.max(.x$n)]
    .x %>% mutate(use = pmin(pmax(bin, min(ok)), max(ok)))
  }) %>%
  ungroup() %>%
  select(pos, bin, use)

bb_thresh <- bb_base %>%
  left_join(bb_lines, by = c("pos", "bin")) %>%
  summarise(bust_line = quantile(player_score, 0.25), median = median(player_score),
            boom_line = quantile(player_score, 0.75), n = n(), .by = c(pos, use)) %>%
  arrange(pos, use) %>%
  # A higher projection should never have a lower bar
  mutate(bust_line = cummax(bust_line), boom_line = cummax(boom_line), .by = pos) %>%
  mutate(across(c(bust_line, median, boom_line), ~round(.x, 1)))

start_rows <- pw %>%
  filter(started) %>%
  mutate(bin = floor(projected_score / BIN) * BIN) %>%
  left_join(bb_lines, by = c("pos", "bin")) %>%
  left_join(bb_thresh %>% select(pos, use, bust_line, boom_line), by = c("pos", "use")) %>%
  mutate(boom = player_score >= boom_line, bust = player_score <= bust_line)

# ── Drafted by this manager, or picked up? ───────────────────────────────────
drafted_by <- d$draft %>%
  filter(season >= 2018) %>%
  distinct(season, franchise_id, pid = as.character(player_id)) %>%
  mutate(own_draft = TRUE)
start_rows <- start_rows %>%
  left_join(drafted_by, by = c("season", "franchise_id", "pid")) %>%
  mutate(own_draft = coalesce(own_draft, FALSE))

# One row per manager + player + season. The page adds these up for whatever
# mix of managers, seasons and positions is picked.
player_seasons <- start_rows %>%
  arrange(week) %>%
  summarise(
    n = n(), pts = round(sum(player_score), 2), sq = round(sum(player_score^2), 1),
    proj = round(sum(projected_score, na.rm = TRUE), 1),
    nb = sum(!is.na(boom)), boom = sum(boom, na.rm = TRUE), bust = sum(bust, na.rm = TRUE),
    team = last(team), own = first(own_draft),
    .by = c(owner, season, pid, pos)
  )
player_info <- pw %>% arrange(season, week) %>%
  summarise(name = last(player_name), img = last(na.omit(img), default = NA), .by = pid) %>%
  filter(pid %in% player_seasons$pid)

best_games <- start_rows %>%
  slice_max(player_score, n = 40, by = owner, with_ties = FALSE) %>%
  bind_rows(start_rows %>% slice_max(player_score, n = 100, with_ties = FALSE)) %>%
  distinct(owner, season, week, pid, .keep_all = TRUE) %>%
  left_join(sched %>% select(season, week, franchise_id, result), by = c("season", "week", "franchise_id")) %>%
  transmute(owner, pid, pos, team, season, week, score = player_score,
            proj = round(projected_score, 1), slot = lineup_slot, result)

pos_by_owner <- start_rows %>%
  summarise(ppg = round(mean(player_score), 2), n = n(), .by = c(owner, pos)) %>%
  mutate(lg = round(sum(ppg * n) / sum(n), 2), rank = rank(-ppg, ties.method = "min"), .by = pos)
