# ══════════════════════════════════════════════════════════════════════════════
# R/current_season.R — everything on the Current Season page
# Source after data_prep.R, bcs.R and draft_value.R
#
# HOW THE ODDS WORK
# Each remaining game is played 10,000 times. A team's score is a random draw
# around its expected score, with the league's typical week-to-week swing (24 pts).
# Expected score:
#   - next week: ESPN's lineup projections, when we have them. These already
#     account for NFL byes and injuries.
#   - later weeks: league average plus a small nudge for how the team has scored
#     so far. The nudge is small on purpose: in this league's history, season
#     scoring average has been a weak guide to later scores.
# ══════════════════════════════════════════════════════════════════════════════

cs_year <- latest_season
cs      <- sched %>% filter(season == cs_year)
cs_week <- max(cs$week)
reg_end_cs <- first(cs$reg_end)
SD_WK <- 24; SHRINK <- 20; N_SIM <- 10000
ids <- 1:12

up <- d$upcoming
has_up <- !is.null(up) && identical(as.integer(up$season), as.integer(cs_year))

reg_games <- cs %>%
  filter(is_reg, franchise_id < opponent_id) %>%
  select(week, a = franchise_id, b = opponent_id, as = franchise_score, bs = opponent_score)
if (has_up) {
  reg_games <- bind_rows(reg_games, up$schedule %>%
    filter(week > cs_week, week <= reg_end_cs, franchise_id < opponent_id) %>%
    transmute(week, a = franchise_id, b = opponent_id, as = NA_real_, bs = NA_real_))
}
post_games <- cs %>% filter(is_playoff, franchise_id < opponent_id) %>%
  select(week, a = franchise_id, b = opponent_id, as = franchise_score, bs = opponent_score)

# ── Expected scores as of each week ──────────────────────────────────────────
league_mean <- mean(cs$franchise_score)
mu_at <- function(w) {
  x <- cs %>% filter(week <= w) %>%
    mutate(dev = franchise_score - mean(franchise_score), .by = week) %>%
    summarise(m = mean(dev), k = n(), .by = franchise_id) %>% arrange(franchise_id)
  round(league_mean + x$m * x$k / (x$k + SHRINK), 2)
}
proj_tot <- if (has_up && !is.null(up$lineups) && nrow(up$lineups) > 0) {
  # Best legal lineup by projection, so an unset lineup isn't punished
  best <- function(p, s) {
    top <- function(ps, n) head(sort(s[p %in% ps], decreasing = TRUE), n)
    fx <- sort(c(sort(s[p == "RB"], decreasing = TRUE)[-(1:2)], sort(s[p == "WR"], decreasing = TRUE)[-(1:2)],
                 sort(s[p == "TE"], decreasing = TRUE)[-1]), decreasing = TRUE)
    sum(top("QB", 1), top("RB", 2), top("WR", 2), top("TE", 1), top("K", 1), top("DST", 1), head(fx, 2), na.rm = TRUE)
  }
  up$lineups %>% filter(week == cs_week + 1, lineup_slot != "IR") %>%
    summarise(proj = best(pos, coalesce(projected_score, 0)), .by = franchise_id) %>% arrange(franchise_id)
} else NULL
has_proj <- !is.null(proj_tot) && nrow(proj_tot) == 12 && min(proj_tot$proj) > 40
mu_next <- if (has_proj) round(league_mean + 0.9 * (proj_tot$proj - mean(proj_tot$proj)), 2) else mu_at(cs_week)

# ── Simulator ────────────────────────────────────────────────────────────────
real_seed <- standings %>% filter(season == cs_year) %>% arrange(franchise_id) %>% pull(seed)

simulate_from <- function(w, n = N_SIM) {
  set.seed(cs_year * 100 + w)
  mu <- mu_at(w)
  draw <- function(wk) matrix(rnorm(n * 12, if (wk == cs_week + 1 && w == cs_week) rep(mu_next, each = n) else rep(mu, each = n), SD_WK), n, 12)
  base <- cs %>% filter(is_reg, week <= w) %>%
    summarise(win = sum(actual_win), pf = sum(franchise_score), .by = franchise_id) %>% arrange(franchise_id)
  win <- matrix(rep(base$win, each = n), n, 12); pf <- matrix(rep(base$pf, each = n), n, 12)
  next_res <- NULL
  if (w < reg_end_cs) for (wk in (w + 1):reg_end_cs) {
    s <- draw(wk); g <- reg_games %>% filter(week == wk); pf <- pf + s
    aw <- s[, g$a, drop = FALSE] > s[, g$b, drop = FALSE]
    win[, g$a] <- win[, g$a] + aw; win[, g$b] <- win[, g$b] + !aw
    if (wk == w + 1) next_res <- list(g = g, aw = aw)
  }
  if (w >= reg_end_cs) {
    seeds <- matrix(rep(order(real_seed), each = n), n, 12)          # seeds[, k] = team seeded k
  } else {
    key <- win + pf / 1e6
    seeds <- matrix((order(rep(seq_len(n), 12), -as.vector(key)) - 1) %/% n + 1, n, 12, byrow = TRUE)
  }
  r <- seq_len(n)
  play <- function(a, b, wk, note = FALSE) {
    if (wk <= w) {   # already played: use what happened
      g <- post_games %>% filter(week == wk)
      i <- which((g$a == a[1] & g$b == b[1]) | (g$a == b[1] & g$b == a[1]))[1]
      wn <- if (g$as[i] >= g$bs[i]) g$a[i] else g$b[i]
      return(rep(wn, n))
    }
    s <- draw(wk); if_else(s[cbind(r, a)] >= s[cbind(r, b)], a, b)
  }
  p1 <- reg_end_cs + 1
  w36 <- play(seeds[, 3], seeds[, 6], p1); w45 <- play(seeds[, 4], seeds[, 5], p1)
  f1 <- play(seeds[, 1], w45, p1 + 1); f2 <- play(seeds[, 2], w36, p1 + 1)
  ch <- play(f1, f2, p1 + 2)
  share <- function(v) tabulate(v, 12) / n
  inpo <- matrix(FALSE, n, 12); for (k in 1:6) inpo[cbind(r, seeds[, k])] <- TRUE
  out <- tibble(franchise_id = ids, week = w,
                playoffs = colMeans(inpo), bye = (tabulate(seeds[, 1], 12) + tabulate(seeds[, 2], 12)) / n,
                semis = share(seeds[, 1]) + share(seeds[, 2]) + share(w36) + share(w45),
                final = share(f1) + share(f2), title = share(ch))
  swing <- NULL
  if (!is.null(next_res)) {
    g <- next_res$g
    swing <- bind_rows(lapply(seq_len(nrow(g)), function(i) {
      x <- next_res$aw[, i]
      tibble(week = w + 1, a = g$a[i], b = g$b[i],
             a_win = mean(inpo[x, g$a[i]]), a_loss = mean(inpo[!x, g$a[i]]),
             b_win = mean(inpo[!x, g$b[i]]), b_loss = mean(inpo[x, g$b[i]]), p_a = mean(x))
    })) %>% mutate(kind = "make the playoffs")
  } else if (w >= reg_end_cs && w < reg_end_cs + 3) {
    pairs <- switch(as.character(w - reg_end_cs),
      "0" = list(c(seeds[1, 3], seeds[1, 6]), c(seeds[1, 4], seeds[1, 5])),
      "1" = list(c(seeds[1, 1], w45[1]), c(seeds[1, 2], w36[1])),
      "2" = list(c(f1[1], f2[1])))
    adv <- switch(as.character(w - reg_end_cs), "0" = cbind(w36, w45), "1" = cbind(f1, f2), "2" = cbind(ch))
    swing <- bind_rows(lapply(seq_along(pairs), function(i) {
      a <- pairs[[i]][1]; b <- pairs[[i]][2]; x <- adv[, i] == a
      tibble(week = w + 1, a = a, b = b, a_win = mean(ch[x] == a), a_loss = 0,
             b_win = mean(ch[!x] == b), b_loss = 0, p_a = mean(x))
    })) %>% mutate(kind = "win the title")
  }
  list(odds = out, swing = swing)
}

START_WK <- 3
sim_weeks <- if (cs_week >= START_WK) START_WK:min(cs_week, reg_end_cs + 3) else integer(0)
# Without the rest of the schedule we can't look ahead mid-season
if (cs_week < reg_end_cs && max(reg_games$week) < reg_end_cs) sim_weeks <- integer(0)
sims <- lapply(sim_weeks, simulate_from)
nm <- function(i) owner_map$owner[match(i, owner_map$franchise_id)]
odds_hist <- bind_rows(lapply(sims, `[[`, "odds")) 
if (nrow(odds_hist)) odds_hist <- odds_hist %>% mutate(owner = nm(franchise_id)) %>% select(-franchise_id)
swings <- bind_rows(lapply(sims, `[[`, "swing"))
if (nrow(swings)) swings <- swings %>%
  mutate(stakes = (a_win - a_loss) + (b_win - b_loss)) %>%
  left_join(bind_rows(reg_games, post_games) %>%
              bind_rows(transmute(., week, a2 = b, b2 = a, as2 = bs, bs2 = as) %>%
                          rename(a = a2, b = b2, as = as2, bs = bs2)) %>%
              select(week, a, b, as, bs), by = c("week", "a", "b")) %>%
  mutate(across(c(a, b), nm))

# ── Streaks ──────────────────────────────────────────────────────────────────
runs_of <- function(flag, wk) {
  r <- rle(flag); e <- cumsum(r$lengths); s <- e - r$lengths + 1
  tibble(val = r$values, len = r$lengths, from = wk[s], to = wk[e])
}
games_cs <- cs %>% filter(result != "BYE") %>% arrange(owner, week)
wl_runs <- games_cs %>% group_by(owner) %>% group_modify(~runs_of(.x$result, .x$week)) %>% ungroup()
wl_streaks <- wl_runs %>% mutate(live = to == max(to), .by = owner) %>%
  filter(val %in% c("W", "L"), len >= 3) %>% arrange(desc(len), desc(to))
current_streak <- wl_runs %>% slice_max(to, n = 1, by = owner) %>% transmute(owner, streak = paste0(val, len))
score_runs <- function(test) cs %>% arrange(owner, week) %>% group_by(owner) %>%
  group_modify(~{ x <- runs_of(test(.x$franchise_score), .x$week)
    x %>% rowwise() %>% mutate(avg = round(mean(.x$franchise_score[.x$week >= from & .x$week <= to]), 1)) %>% ungroup() }) %>%
  ungroup() %>% filter(val, len >= 3) %>% mutate(live = to == cs_week) %>% arrange(desc(len), desc(avg))
hot  <- score_runs(function(x) x >= 130)
cold <- score_runs(function(x) x < 110)

# ── Game notes ───────────────────────────────────────────────────────────────
flow <- if (file.exists("data/game_flow.rds")) readRDS("data/game_flow.rds") else NULL
if (!is.null(flow) && flow$season != cs_year) flow <- NULL
all_games <- cs %>% filter(!is.na(opponent_id), franchise_id < opponent_id) %>%
  transmute(week, a_id = franchise_id, a = owner, b = opponent, as = franchise_score, bs = opponent_score,
            margin = round(abs(margin), 2), winner = if_else(as >= bs, a, b), loser = if_else(as >= bs, b, a),
            type = if_else(is_elim, "Playoffs", if_else(is_reg, "Regular", "Consolation")))
if (!is.null(flow)) all_games <- all_games %>%
  left_join(flow$summary %>% transmute(week, a_id, lead_changes, comeback = round(comeback, 1),
              last_flip = format(last_flip, "%a %I:%M %p", tz = "America/Chicago")), by = c("week", "a_id"))
top_flow <- if (!is.null(flow)) flow$lines %>%
  semi_join(all_games %>% slice_max(lead_changes, n = 8, with_ties = FALSE), by = c("week", "a_id")) %>%
  mutate(margin = round(margin, 1)) else NULL

# ── Starts and sits of the week ──────────────────────────────────────────────
pw_cs <- starters %>% filter(season == cs_year) %>%
  left_join(nfl$team_info %>% select(team = team_abbr, logo = team_logo_espn), by = "team") %>%
  mutate(img = if_else(pos == "DST", logo, headshot_url), gid = if_else(pos == "DST", paste0("DST_", team), gsis_id),
         started = !lineup_slot %in% c("BE", "IR"))
start_wk <- pw_cs %>% filter(started, projected_score > 0) %>% mutate(over = player_score - projected_score) %>%
  slice_max(over, n = 5, by = week, with_ties = FALSE) %>%
  transmute(week, owner, player = player_name, pos, img, score = player_score, proj = round(projected_score, 1), over = round(over, 1))
sit_wk <- pw_cs %>% filter(lineup_slot == "BE", pos != "QB") %>%
  slice_max(player_score, n = 5, by = week, with_ties = FALSE) %>%
  transmute(week, owner, player = player_name, pos, img, score = player_score, proj = round(projected_score, 1))
dud_wk <- pw_cs %>% filter(started, projected_score > 0) %>% mutate(over = player_score - projected_score) %>%
  slice_min(over, n = 1, by = week, with_ties = FALSE) %>%
  transmute(week, owner, player = player_name, pos, img, score = player_score, proj = round(projected_score, 1), over = round(over, 1))

# ── Best possible lineup each week ───────────────────────────────────────────
best_lineup <- function(p, s) {
  srt <- function(x) sort(s[p == x], decreasing = TRUE)
  rb <- srt("RB"); wr <- srt("WR"); te <- srt("TE")
  fx <- sort(c(rb[-(1:2)], wr[-(1:2)], te[-1]), decreasing = TRUE)
  sum(head(srt("QB"), 1), head(rb, 2), head(wr, 2), head(te, 1), head(srt("K"), 1), head(srt("DST"), 1), head(fx, 2))
}
optimal <- pw_cs %>% filter(lineup_slot != "IR") %>%
  summarise(best = best_lineup(pos, player_score), .by = c(week, franchise_id)) %>%
  left_join(cs %>% select(week, franchise_id, owner, franchise_score, opponent_score, is_reg, result, actual_win), by = c("week", "franchise_id")) %>%
  mutate(best = pmax(best, franchise_score))
bench <- optimal %>% filter(is_reg) %>%
  summarise(actual = round(mean(franchise_score), 1), ideal = round(mean(best), 1),
            left = round(mean(best - franchise_score), 1),
            eff = round(sum(franchise_score) / sum(best) * 100, 1),
            w = sum(result == "W"), l = sum(result == "L"),
            ideal_w = sum(best > opponent_score), n = n(), .by = owner) %>%
  mutate(record = paste0(w, "-", l), ideal_record = paste0(ideal_w, "-", n - ideal_w), wins_lost = ideal_w - w)

# ── Schedule: strength, and what if you'd had someone else's? ────────────────
reg_cs <- cs %>% filter(is_reg)
team_ppg <- reg_cs %>% summarise(ppg = mean(franchise_score), w = mean(actual_win), .by = owner)
sos_tbl <- reg_cs %>% left_join(team_ppg, by = c("opponent" = "owner")) %>%
  summarise(opp_ppg = round(mean(ppg), 1), opp_win = round(mean(w), 3), pa = round(mean(opponent_score), 1),
            tough = sum(opponent_score >= weekly_median), .by = owner) %>%
  mutate(rank = rank(-opp_ppg, ties.method = "min")) %>% arrange(rank)
swap <- expand_grid(team = owners_list, sched_of = owners_list) %>% rowwise() %>%
  mutate(rec = list({
    o <- reg_cs %>% filter(owner == sched_of) %>% select(week, opp = opponent)
    mine <- reg_cs %>% filter(owner == team) %>% select(week, s = franchise_score)
    x <- o %>% mutate(opp = if_else(opp == team, sched_of, opp)) %>% left_join(mine, by = "week") %>%
      left_join(reg_cs %>% select(week, opp = owner, os = franchise_score), by = c("week", "opp"))
    c(sum(x$s > x$os), sum(x$s < x$os))
  })) %>% ungroup() %>% mutate(w = vapply(rec, `[`, 0, 1), l = vapply(rec, `[`, 0, 2)) %>% select(-rec)

# ── Stat leaders among started players ───────────────────────────────────────
STATS <- c("pass_yds", "pass_td", "pass_int", "rush_yds", "rush_td", "rec", "rec_yds", "rec_td", "fum_lost", "other_td")
stat_rows <- pw_cs %>% filter(started, pos != "DST") %>%
  left_join(fw %>% filter(season == cs_year) %>% select(week, gsis_id, all_of(STATS)), by = c("week", "gsis_id")) %>%
  mutate(across(all_of(STATS), ~coalesce(.x, 0)),
         yds = pass_yds + rush_yds + rec_yds, td = pass_td + rush_td + rec_td + other_td, turnovers = pass_int + fum_lost)
SUMS <- c(STATS, "yds", "td", "turnovers")
player_stats_cs <- stat_rows %>%
  summarise(across(all_of(SUMS), sum), pts = round(sum(player_score), 1), starts = n(), img = last(img),
            .by = c(owner, player_name, pos)) %>% rename(player = player_name)
team_stats_cs <- stat_rows %>% summarise(across(all_of(SUMS), sum), .by = c(owner, pos))

# ── What-if draft ────────────────────────────────────────────────────────────
wk_pts <- fw %>% filter(season == cs_year, week <= reg_end_cs, week <= cs_week)
whatif_picks <- picks %>% filter(season == cs_year) %>% arrange(overall) %>%
  transmute(overall, round, owner, gid = gsis_id, player = player_name, pos)
undrafted_top <- wk_pts %>% filter(!gsis_id %in% whatif_picks$gid) %>%
  summarise(total = sum(pts), player = last(player), pos = last(npos), .by = gsis_id) %>%
  filter(pos %in% c("QB", "RB", "WR", "TE")) %>% slice_max(total, n = 60, with_ties = FALSE) %>%
  transmute(overall = 999L, round = NA_integer_, owner = NA_character_, gid = gsis_id, player, pos)
whatif_players <- bind_rows(whatif_picks, undrafted_top) %>% filter(!is.na(gid))
whatif_weekly <- wk_pts %>% filter(gsis_id %in% whatif_players$gid) %>% transmute(gid = gsis_id, week, pts)
whatif_starts <- pw_cs %>% filter(started, week <= reg_end_cs) %>% transmute(owner, gid, week, pts = player_score) %>%
  filter(gid %in% whatif_players$gid)

# ── Summary table ────────────────────────────────────────────────────────────
cs_table <- standings %>% filter(season == cs_year) %>%
  select(owner, team = franchise_name, seed, made_playoffs, w = h2h_wins, l = h2h_losses, t = h2h_ties, league_rank) %>%
  left_join(team_ppg %>% transmute(owner, ppg = round(ppg, 1)), by = "owner") %>%
  left_join(current_streak, by = "owner") %>%
  left_join(bcs_weekly %>% filter(season == cs_year) %>% filter(week == max(week)) %>%
              transmute(owner, bcs_rank = rank, bcs = round(bcs, 3)), by = "owner") %>%
  left_join(woe_by_season %>% filter(season == cs_year) %>% select(owner, woe), by = "owner") %>%
  arrange(seed)
bracket <- bind_rows(all_games %>% filter(type == "Playoffs") %>% mutate(done = TRUE),
                     if (nrow(swings) && any(is.na(swings$as) & swings$kind == "win the title"))
                       swings %>% filter(week > cs_week, kind == "win the title") %>% transmute(week, a, b, p_a, done = FALSE))
