# Processed data

| File | What it is | Written by |
|---|---|---|
| `cbb_training_clean.csv` | **Frozen** training file of the bracket model test. 2008 to 2025 come from the March 2026 build, with 2026 added later | Not rebuildable. Every writer refuses this path ([src/frozen_inputs.py](../../src/frozen_inputs.py)) |
| `powered_game_predictions_2010_2026.csv`, `powered_round_probabilities_2010_2026.csv` | Bracket model test, by game and by round. The round odds are post-First-Four | `scripts/run_powered_comparison.py score` |
| `round_predictions_2021.csv` to `round_predictions_2025.csv` | Older ridge model, run on September 29, 2026 | `scripts/run_bracket_evaluation.py`, which now adds a date tag |
| `<topic>_sample.csv` | Input of each topic study | `scripts/topics/build_<topic>_sample.py` |
| `team_avg_top3_guard_height_2026.csv` | 2026 guard heights for the size study | `scripts/data/build_team_avg_top3_guard_height_2026.py` |
| `cbbtrainingdata_20260308.csv`, `cbbtrainingdata_last2seasons_20260308.csv` | Full export of the original pipeline and its last two seasons | `scripts/run_pipeline.py` |

New pipeline runs write `cbbtrainingdata_YYYYMMDD.csv`, `cbbtrainingdata_last2seasons_YYYYMMDD.csv` and
`cbb_training_clean_YYYYMMDD.csv` here. To make the clean file from an existing export:

```bash
python scripts/data/build_clean_training_data.py data/processed/cbbtrainingdata_20260308.csv
```

`selection_sunday/` holds the output of `scripts/predict_selection_sunday.py`.
