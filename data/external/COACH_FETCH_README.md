# Coach tournament experience: the older fetch

Use `python scripts/data/enrich_team_history_cache.py` instead. It computes the same columns from
`data/raw/team_history_cache.csv` in about 20 seconds, with no download.

The older scripts fetch each coach's NCAA tournament appearances, wins and losses over five years, plus years with the
program, for each team and year. The original pipeline reads `coach_tournament_experience*.csv` only when those columns
are missing from its base table.

Bart Torvik's site answers plain requests with a browser check, so R and Python requests are blocked. A real browser
session through Playwright gets past it:

```bash
pip install playwright && playwright install chromium
python scripts/data/fetch_coach_experience.py --fetch --playwright --max-teams 20   # trial run, 5 to 10 minutes
python scripts/data/fetch_coach_experience.py --fetch --playwright                  # about 367 teams, 1.5 to 2 hours
```

Other routes:

- **R:** install Rtools 4.4, run `remotes::install_github("andreweatherman/toRvik")`, then
  `Rscript scripts/data/fetch_coach_experience.R`.
- **By hand:** run `python scripts/data/fetch_coach_experience.py` to write a template of zeros, then fill it from
  [Sports Reference coach pages](https://www.sports-reference.com/cbb/coaches/).
