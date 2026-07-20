# Fantasy League Website — Update Guide

## Files in this update

### New files to ADD:
- `R/nflverse_data.R` — Run once to download nflverse data (game dates, headshots, logos, OPRK)
- `R/data_prep.R` — **REPLACES** your existing data_prep.R (all fixes included)
- `players.qmd` — New page: Player profiles with headshots
- `draft.qmd` — New page: Draft analysis
- `nfl_teams.qmd` — New page: NFL teams by manager with logos
- `scatter.qmd` — New page: Points scatter (PF vs PA)

### Files to UPDATE:
- `_quarto.yml` — Add new nav entries
- `index.qmd` — Add points above mean/median plots
- `managers.qmd` — Add points above mean/median by-manager plots

---

## Setup Steps

### 1. Install new R packages

```r
install.packages(c("nflreadr", "nflplotR", "ggpath"))
```

### 2. Run the nflverse data download

```r
setwd("path/to/fantasy-league")
source("R/nflverse_data.R")
```

This creates `data/nflverse_joined.rds` with:
- Real game dates for every NFL week (fixes month determination)
- Player ID crosswalk (ESPN → GSIS → headshots)
- Team logos and colors
- Opponent position rankings (OPRK)

### 3. Replace data_prep.R

Copy the new `R/data_prep.R` over the old one.

### 4. Add new pages

Copy `players.qmd`, `draft.qmd`, `nfl_teams.qmd`, `scatter.qmd` into the project root.

### 5. Update _quarto.yml navbar

Add these to the navbar `left:` section:

```yaml
  navbar:
    left:
      - text: "Leaderboards"
        href: index.qmd
      - text: "Manager Profiles"
        href: managers.qmd
      - text: "Head-to-Head"
        href: h2h.qmd
      - text: "Season Explorer"
        href: seasons.qmd
      - text: "Player Profiles"
        href: players.qmd
      - text: "Draft Analysis"
        href: draft.qmd
      - text: "NFL Teams"
        href: nfl_teams.qmd
      - text: "Points Scatter"
        href: scatter.qmd
```

### 6. Rebuild

```cmd
rmdir /s /q _freeze
rmdir /s /q docs
quarto render
```

---

## What Each Fix Addresses

### Month Determination (FIXED)
**Before:** Approximated from week number (week 1-4 = Sep, 5-8 = Oct, etc.)
**After:** Joins nflverse games.csv to get actual gameday dates. NFL Week 1
can be Sept 5 or Sept 14 depending on the year — now it uses the real date.
December records now include postseason games that fall in December/January.

### Al & Mitch Playoff Records (FIXED)
**Before:** Playoff weeks where a manager had a bye (no opponent) caused NA issues.
The schedule table only contains rows for games actually played — if you have a
first-round bye, you simply don't appear in that week's schedule.
**After:** Postseason records now count only games played. No more NAs.
Also separated into three categories:
- **Postseason Success** — all games past regular season
- **Playoff Success** — postseason games for teams that finished 1-6
- **Sacko Success** — postseason games for teams that finished 7-12

### Points Above Mean/Median Plots (NEW)
Added to index.qmd and managers.qmd:
- Bar chart of average points above/below weekly median, by manager (overall)
- By-season line chart for each manager
- Same for mean
- Percentage of weeks above median/mean

### Points Scatter (NEW page: scatter.qmd)
- Every team-season as a dot: X = Points For, Y = Points Against
- Colors: Gold = Champion, Green = Playoffs, Red = Sacko, Gray = Missed
- Filter by manager or view all
- Hover for details

---

## Additional Ideas Implemented

### 10 Player Profile Ideas (in players.qmd)

1. **Most Points by Manager** — Top 10 single-game performances for each manager
2. **Points Above/Below Projection** — Per-start vs projected, by season and position
3. **Boom/Bust Rate** — Games at 2x projected (boom) vs 0.5x projected (bust)
4. **Player Consistency Score** — Std dev and CV% of weekly scores (min 5 starts)
5. **Player Loyalty Index** — Players rostered across 2+ seasons by same manager
6. **Waiver Wire Gems** — (computed via draft join: undrafted players who produced)
7. **Streaming Success** — One-week starts at K/DST/QB and their avg points
8. **Positional Scarcity Advantage** — How much better than league avg at each position
9. **Best Individual Games** — Searchable table of top single-week scores
10. **OPRK at Time of Start** — (in data_prep.R, joinable): opponent rank when you started a player

*Note: OPRK is computed in nflverse_data.R but the join to individual starts
requires matching the player's opponent in that week to the defensive ranking.
To add this to the player page, add this join in data_prep.R:*

```r
# In the starters section, after joining player IDs:
if (!is.null(nfl) && !is.null(nfl$oprk_weekly)) {
  # Need opponent for each start: get from nflverse player_stats
  active_starters <- active_starters %>%
    left_join(
      nfl$oprk_weekly %>% select(season, week, defense, position, oprk_weekly),
      by = c("season", "week", 
             # 'team' here is the player's team, opponent is the defense
             # Need to derive opponent — join via schedule
             )
    )
}
```

### 5 Additional Draft Ideas (in draft.qmd)

1. **Draft Capital Efficiency** — Points produced per pick by round, by manager
2. **Round-by-Round Hit Rate** — % of picks finishing as top-24 at position
3. **Position Run Analysis** — When each position was first drafted each year
4. **Best Late Steals / Worst Early Busts** — Round 5+ breakouts vs Rd 1-3 busts
5. **Positions Before Round X vs Team Points** — Interactive scatter: adjust round threshold, see if drafting more RBs early correlates with winning

### 5 NFL Teams by Manager Ideas (in nfl_teams.qmd)

1. **Team Diversity Index** — Unique NFL teams started, per manager
2. **Conference/Division Leanings** — AFC vs NFC split, division breakdown
3. **Points Production by Team** — Total and per-start points from each NFL franchise
4. **Team Efficiency** — Avg points per start by NFL team (min 10 starts)
5. **Team Logo Gallery** — Visual display with logos, start counts, avg points
