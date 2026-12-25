# Scripts

Run everything from the project root, for example `python scripts/run_powered_comparison.py score`.

## Main commands

| Script | What it does |
|---|---|
| `run_game_model.py` | Game model: walk-forward forecasts, comparison with T-Rank, and the 2027 weights |
| `run_powered_comparison.py score` | Reproduces the bracket model's test against seed-pair win rates. Never run `select`: the model choice is frozen |
| `predict_selection_sunday.py` | Bracket model's odds of reaching each round for a given bracket |
| `draw_game_model_chart.py` | Redraws the game model chart on the front page from the saved scores |
| `sensitivity_2026_inputs.py` | Repeats the frozen test with 2026 ratings refreshed to Selection Sunday |
| `run_bracket_evaluation.py` | Older ridge model walked forward from 2021, replaced by `score` |
| `run_analysis.py` | Older single-season holdout analysis, also run by `run_pipeline.py --holdout YEAR` |
| `run_pipeline.py`, `run_pipeline.R` | Original data build and seed-group models, in Python and R |
| `install_deps.R` | Installs the R packages the R pipeline needs |

What each command writes and how to confirm a match: [docs/reproducibility.md](../docs/reproducibility.md).

## topics/

The eight topic studies. Results are listed in [reports/](../reports/README.md). Each topic runs in this order:

1. `build_<topic>_sample.py` writes `data/processed/<topic>_sample.csv`.
2. `<topic>_analysis_01_*.py` covers the topic over time.
3. `<topic>_analysis_02_04.py` compares the metric with tournament finish: pooled, by year and by seed group.
4. `<topic>_analysis_05_07.py` covers team types, eras and the 2026 field.

For example: `python scripts/topics/build_tempo_sample.py`. Seven of the eight committed samples were built before
the 2026 results were added, so a rebuild fills in 2026 seeds and finishes and changes the 2026 field tables.

Checks across topics:

- `robustness_checks.py` rebuilds each published number, then adds bootstrap intervals, permutation tests and a
  multiple-comparison correction. It writes [reports/robustness/](../reports/robustness/robustness_summary.md).
- `team_traits_vs_finish.py` compares 12 statistics with tournament finish before and after accounting for seed, and
  draws the front-page chart.
- `series_metric_inference.py` tests metric associations one tournament at a time, from a prepared input folder.

Helpers: `*_analysis_common.py`, `position_group_features.py`, `add_center_porpag_feature.py` and
`size_big_man_over_time.py`.

## data/

Fetching, building and checking the raw tables. The run order is in
[docs/data_lineage.md](../docs/data_lineage.md). Sources, run times and rate limits are in
[docs/data_sources.md](../docs/data_sources.md).

| Scripts | Purpose |
|---|---|
| `fetch_team_tables.py`, `populate_team_history_cache.py`, `fetch_player_stats.py`, `fetch_2026_player_heights.py` | Pull tables from Bart Torvik |
| `fetch_tournament_games.py`, `fetch_seed_history.py` | Re-fetch the game files into `data/raw/refetch/<date>/` for comparison, never over the frozen copies |
| `fetch_coach_experience.py`, `fetch_coach_experience.R` | Older coach-experience pull, replaced by `enrich_team_history_cache.py` |
| `enrich_team_history_cache.py`, `recompile_all_trank_team_tables.py` | Build the assembled team tables |
| `ingest_2026.py`, `qa_2026_data.py` | Add the 2026 season, then check it and write its manifest |
| `build_clean_training_data.py`, `rebuild_from_raw.py`, `build_team_avg_top3_guard_height_2026.py` | Build date-tagged training files and the 2026 guard heights |
| `check_missing_seeds.py` | Lists seed lines with missing tournament teams |

## archive/

One-off helpers from earlier work, kept for reference. Nothing else in the project runs them.
