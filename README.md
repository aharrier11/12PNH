# 12PNH — Fantasy Football League Archive

Interactive league history site built with [Quarto](https://quarto.org/) and R.

## Quick Start (local)

### Prerequisites
- [R](https://cran.r-project.org/) (4.1+)
- [Quarto](https://quarto.org/docs/get-started/) (1.3+)
- R packages:

```r
install.packages(c("dplyr", "tidyr", "plotly", "DT", "ffscrapr", "htmltools"))
```

### Build the site

1. Put your `all_seasons_combined.rds` in the `data/` folder
2. From the project root:

```bash
quarto render
```

3. Open `docs/index.html` in your browser

### Update data during the season

```r
# Set your credentials
Sys.setenv(ESPN_SWID = "{your-swid}", ESPN_S2 = "your-s2", LEAGUE_ID = "556820")

# Pull latest
source("R/update_data.R")

# Rebuild site
# (run `quarto render` in terminal)
```

### Preview locally

Pages need fresh NFL data, so run these from the project folder first (no ESPN login needed):

```bash
git pull
Rscript R/nflverse_data.R
Rscript R/game_flow.R
quarto render
```

### Handy links and files

- Manager display names: `R/names.R`
- Skip the popup on your device: open the site once with `?drew=1` (undo with `?drew=0`)
- Preview the popup: `scatter.html?toll=test`
- League backup: `archive/` (see `archive/README.txt`)

## Deploy to GitHub Pages

1. Create a new GitHub repo
2. Push this project to it
3. In repo Settings → Pages → set source to "Deploy from a branch" → `main` → `/docs`
4. Add repo Secrets (Settings → Secrets → Actions):
   - `ESPN_SWID` — your SWID cookie
   - `ESPN_S2` — your espn_s2 cookie  
   - `LEAGUE_ID` — `556820`
5. The GitHub Action runs Tuesday mornings, September-January, or trigger it manually from the Actions tab. It commits the rebuilt site to `main`, so run `git pull` before editing locally. GitHub disables scheduled workflows after 60 days without repo activity, so re-enable it on the Actions tab each September.

## Project Structure

```
fantasy-league/
├── _quarto.yml          # Site configuration
├── styles.css           # Custom styling
├── index.qmd            # Home page (overview, champions, trends)
├── managers.qmd         # Manager Profiles (dropdown filter)
├── records.qmd          # Leaderboards & all-time records
├── h2h.qmd              # Head-to-Head comparison tool
├── seasons.qmd          # Season Explorer (dropdown by year)
├── R/
│   ├── data_prep.R      # Shared data processing (sourced by pages)
│   └── update_data.R    # ESPN data pull script (for GitHub Actions)
├── data/
│   └── all_seasons_combined.rds
├── docs/                # Rendered site (auto-generated)
└── .github/
    └── workflows/
        └── update-site.yml
```

## Pages

- **Home** — Championship history, all-time win%, luck vs skill, scoring trends
- **Manager Profiles** — Select a manager → see their full career: season records, scoring trends, WOE, monthly splits, H2H, favorite players, flex tendencies, position averages
- **Leaderboards** — Sortable tables for every stat: records, consistency, playoffs, close games, position production, single-season bests
- **Head-to-Head** — Pick two managers → see their rivalry: record, margin distribution, game log, season-by-season breakdown
- **Season Explorer** — Pick a season → see standings, weekly scores chart, results table
