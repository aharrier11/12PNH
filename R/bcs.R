# ══════════════════════════════════════════════════════════════════════════════
# R/bcs.R — BCS-style rankings for every week of every season
#
# Source after data_prep.R. Like the old college formula, the score averages three
# equal parts, each worth 0 to 1 based on rank among the league:
#   1. "Coaches poll":  win-loss record, points as the tiebreak
#   2. "Harris poll":   all-play record (how you'd do against everyone each week)
#   3. "Computers":     average of
#        a. power rating: point margin (capped at 40) adjusted for opponents
#        b. RPI: 25% your record, 50% opponents' records, 25% their opponents'
# Home/away is left out: ESPN labels a home team, but it doesn't affect scoring.
#
# BCS title game: #1 vs #2 after the regular season, decided by what those two
# teams actually scored in championship week.
# ══════════════════════════════════════════════════════════════════════════════

rank_points <- function(x) (length(x) - rank(-x, ties.method = "average")) / (length(x) - 1)

bcs_week <- function(g) {
  ids <- sort(unique(g$franchise_id)); n <- length(ids)
  i <- match(g$franchise_id, ids); j <- match(g$opponent_id, ids)
  games  <- tabulate(i, n)
  wp     <- as.vector(tapply(g$actual_win, factor(i, seq_len(n)), sum)) / games
  pf     <- as.vector(tapply(g$franchise_score, factor(i, seq_len(n)), sum))
  allp   <- as.vector(tapply(g$expected_win, factor(i, seq_len(n)), mean))
  M      <- matrix(tabulate((j - 1) * n + i, n * n), n, n)      # games played vs each opponent
  # Opponents' win% leaves out games against you, as in the real RPI
  W      <- as.vector(tapply(g$actual_win, factor(i, seq_len(n)), sum))
  wins_v <- matrix(0, n, n); for (k in seq_along(i)) wins_v[i[k], j[k]] <- wins_v[i[k], j[k]] + g$actual_win[k]
  owp <- vapply(seq_len(n), function(a) {
    b <- which(M[a, ] > 0); left <- games[b] - M[b, a]
    v <- ifelse(left > 0, (W[b] - wins_v[b, a]) / left, 0.5)
    sum(v * M[a, b]) / sum(M[a, b])
  }, 0)
  oowp <- as.vector(M %*% owp) / games
  rpi  <- 0.25 * wp + 0.5 * owp + 0.25 * oowp
  # Power rating: rating = average capped margin + average opponent rating.
  # The small ridge keeps it stable early in the season.
  mg  <- as.vector(tapply(pmax(pmin(g$margin, 40), -40), factor(i, seq_len(n)), sum))
  srs <- solve(diag(games + 1) - M + 1 / n, mg)
  tibble(
    franchise_id = ids, win_pct = wp, all_play = allp, power = srs - mean(srs),
    sos = owp * 2 / 3 + oowp / 3, rpi = rpi, pf = pf,
    poll    = rank_points(wp + pf / 1e6),
    harris  = rank_points(allp),
    computer = (rank_points(srs) + rank_points(rpi)) / 2
  ) %>%
    mutate(bcs = (poll + harris + computer) / 3,
           rank = rank(-(bcs + allp / 1e4 + pf / 1e9), ties.method = "first"))
}

bcs_weekly <- bind_rows(lapply(seasons_covered, function(yr) {
  s <- sched %>% filter(season == yr, is_reg, !is.na(opponent_id))
  bind_rows(lapply(sort(unique(s$week)), function(w)
    bcs_week(s %>% filter(week <= w)) %>% mutate(season = yr, week = w)))
})) %>%
  left_join(owner_map, by = "franchise_id") %>%
  left_join(franchise_names %>% select(owner, season, team = franchise_name), by = c("owner", "season"))

bcs_final <- bcs_weekly %>%
  left_join(standings %>% select(season, franchise_id, reg_done, league_rank, seed),
            by = c("season", "franchise_id")) %>%
  filter(week == max(week), .by = season) %>%
  arrange(season, rank)

final_week_scores <- sched %>%
  filter(week == reg_end + 3) %>%
  select(season, franchise_id, title_score = franchise_score)

bcs_titles <- bcs_final %>%
  filter(reg_done, rank <= 2) %>%
  left_join(final_week_scores, by = c("season", "franchise_id")) %>%
  arrange(season, rank) %>%
  summarise(
    no1 = owner[1], no1_team = team[1], no1_score = title_score[1],
    no2 = owner[2], no2_team = team[2], no2_score = title_score[2],
    bcs_champ = case_when(is.na(no1_score) | is.na(no2_score) ~ NA_character_,
                          no1_score >= no2_score ~ no1, TRUE ~ no2),
    .by = season
  ) %>%
  left_join(champions %>% select(season, real_champ = owner), by = "season")

bcs_title_counts <- owner_map %>% select(owner) %>%
  left_join(bcs_titles %>% count(owner = bcs_champ, name = "bcs_titles"), by = "owner") %>%
  left_join(bcs_titles %>% select(season, no1, no2) %>% pivot_longer(c(no1, no2), values_to = "owner") %>%
              count(owner, name = "title_games"), by = "owner") %>%
  left_join(bcs_titles %>% count(owner = no1, name = "no1_finishes"), by = "owner") %>%
  mutate(across(-owner, ~replace_na(.x, 0L)))
