# Data sources

Most tables come from [Bart Torvik](https://barttorvik.com). The game model's Kaggle and T-Rank files have their own
pages: [kaggle/](../data/external/kaggle/README.md) and [trank_pregame/](../data/external/trank_pregame/README.md).
What each committed file holds is in [data/](../data/README.md).

## Collection scripts and run times

The committed tables are complete, so none of these are needed to reproduce the results.

| Script | What it does | Estimated time |
|---|---|---|
| `scripts/data/fetch_team_tables.py` | Team tables per year, 2008 to 2025 | 2 to 5 min, or 5 to 15 min through a browser |
| `scripts/data/populate_team_history_cache.py` | Coach, seed and finish for about 367 teams. Needs Playwright | 1.5 to 2 hours |
| `scripts/data/fetch_player_stats.py` | Player season stats, all years | 3 to 4 min |
| `scripts/data/fetch_tournament_games.py`, `scripts/data/fetch_seed_history.py` | Tournament games, written to `data/raw/refetch/<date>/` | not timed |
| `python scripts/run_pipeline.py --prep-raw` | Coach-experience columns, then the assembled tables. No download | 40 sec |
| `python scripts/run_pipeline.py` | Date-tagged training data and the original models | 10 to 25 min |
| `python scripts/run_pipeline.py --refresh-team-history` | The same, after rebuilding the team-history cache | 1.5 to 2.5 hours |

Some scripts fall back to a real browser when the site blocks plain requests. To allow that:
`pip install playwright && playwright install chromium`.

## Rate limits and terms

Use the bulk files below at a slow request rate, and do not scrape page by page. Follow Bart Torvik's terms of use.
Torvik describes the bulk files on [Adam's WI Sports Blog](https://adamcwisports.blogspot.com/p/data.html).

| Data | Address |
|---|---|
| Most tables as CSV or JSON | Add `&csv=1` or `&json=1` to the page address, before any `#` |
| Team results for a season | `https://barttorvik.com/YYYY_team_results.csv` or `.json` |
| Team tables, with height and experience | [team-tables_each.php](https://barttorvik.com/team-tables_each.php) with `?csv=1` |
| Ratings as of a date | `/timemachine/team_results/YYYYMMDD_team_results.json.gz` |
| Schedules | `YYYY_super_sked.csv`, `YYYY_master_sked.csv` |
| Game stats | `getgamestats.php?year=YYYY&csv=1` |
| Player stats | `getadvstats.php?year=YYYY&csv=1`, with this [column key](https://www.dropbox.com/s/ryugeykvntto5ji/pstatheaders.xlsx?dl=0) |

## Team tables

`fetch_team_tables.py` pulls the regular-season table (`type=R`) for each year into `data/external/sources/`. The type
and years are set in [configs/default.yaml](../configs/default.yaml), and 2020 is left out. Options:

- `--year-start YYYY`, `--year-end YYYY`: limit the years
- `--no-playwright`: skip the browser fallback
- `--out-dir PATH`: write somewhere else

If the script fails, open the [team tables page](https://barttorvik.com/team-tables_each.php), pick a year, save the
table as `trank_team_table_data_YYYY.csv`, and put it in `data/external/sources/`. The column order is in
[data_lineage.md](data_lineage.md#columns).

## Coach experience

`python scripts/data/enrich_team_history_cache.py` computes four columns from `data/raw/team_history_cache.csv`:

| Column | Meaning |
|---|---|
| `coach_tourn_appearances_5y` | NCAA tournaments the head coach reached in the prior five tournament years, leaving out 2020 |
| `coach_tourn_wins_5y`, `coach_tourn_losses_5y` | The coach's tournament wins and losses in those years |
| `coach_years_with_program` | Years in a row with this program, including the current one |

The cache starts in 2008. Years with the program are therefore capped (6 in 2013, 19 in 2026) and understate longer
tenures. The five-year counts are complete only from 2013, which is why the coach analyses start there.

The original pipeline adds `coach_tourn_win_pct_5y`, `coach_tourn_games_5y` and `coach_avg_wins_per_appearance`. An
older fetch of the same data is described in [COACH_FETCH_README.md](../data/external/COACH_FETCH_README.md).

## Player stats

`data/raw/player_stats/` has one file per year, 2008 to 2026 without 2020, plus `player_advanced_all.csv`. In total
there are about 86,000 player seasons.

- **2008 to 2023:** files from the [toRvik-data repository](https://github.com/andreweatherman/toRvik-data)
- **2024 on:** Torvik's `getadvstats.php`

The columns match `bart_player_season(stat='advanced')` in the
[toRvik R package](https://torvik.dev/reference/bart_player_season.php).

**These stats include NCAA tournament games.** They are season totals, so for 2008 to 2025 tournament teams every rate
is partly measured on the results. That affects anything built from them, such as `max_c_porpag` in the size study.
The 2026 file was pulled before the 2026 tournament.

## Training data

`data/processed/cbb_training_clean.csv` has one row per team and year: Torvik's stats, coach experience, conference
flags, seed, and outcomes (`result`, `round`, and flags from `Round2` to `Champ`). It is frozen and cannot be rebuilt.
See [Frozen inputs](reproducibility.md#frozen-inputs).

A new pipeline run writes `cbb_training_clean_YYYYMMDD.csv` instead. To make that file from an existing export:

```bash
python scripts/data/build_clean_training_data.py data/processed/cbbtrainingdata_20260308.csv
```

## Optional files for the R pipeline

The R pipeline can check its 2023 predictions if these are supplied. None are in the repository, and the step is skipped
without them.

| File or data frame | What it holds |
|---|---|
| `data/external/cleanteam.xlsx` | 2023 tournament teams |
| `data/external/teamdata23.csv` | 2023 team stats, same layout as the team tables |
| `holdout_actual_results` | Actual 2023 results, one row per team with its round |
