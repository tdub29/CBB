# Reproducing the results

Use Python 3.12 and run everything from the project root. The front page lists the commands. This page says what
each one writes, how to confirm a match, and which inputs are frozen.

## What each command does

| Command | What it does | Timing label |
|---|---|---|
| `scripts/run_powered_comparison.py score` | Scores the frozen `log5` model against seed-pair win rates | retrospective |
| `scripts/predict_selection_sunday.py --year Y --bracket CSV --semis R1-R2,R3-R4` | `log5` odds by round for a 68-team bracket. Each First Four slot is weighted by its `log5` play-in probability | `selection_sunday` |
| the same, with a 64-team CSV | Odds for a field with no play-in games left | `64_team_field` |
| `scripts/predict_selection_sunday.py --year Y --from-games` | Odds for the field the scored test used, rebuilt from the games, so it knows the First Four winners | `post_first_four` |
| `scripts/draw_game_model_chart.py` | Redraws the game model chart on the front page from the saved scores | none |
| `scripts/topics/team_traits_vs_finish.py` | The front-page table and chart of 12 team statistics, before and after accounting for seed | retrospective |
| `scripts/run_game_model.py backtest`, then `compare` | Walk-forward forecasts of the [game model](game_model.md) and their scores against T-Rank | retrospective |
| `scripts/run_bracket_evaluation.py` | The older ridge model walked forward from 2021, replaced by `score`. Writes `_<out-tag>` files | retrospective |
| `scripts/run_pipeline.py` | The original data build and seed-group models. Writes `cbb_training_clean_<YYYYMMDD>.csv`, never the frozen file | none |

The bracket CSV needs `Team,Seed,Region` with Torvik's team names. Other columns are ignored. `--semis` names the
national semifinal pairing, which was East-South and West-Midwest in 2026.

The round odds in `powered_round_probabilities_2010_2026.csv` are post-First-Four: they use the 64-team field after
the play-in games. A score computed after the games is not prospective evidence. The first prospective bracket test
will be a `selection_sunday` run made before the 2027 tournament tips off.

## Confirming a match

The published numbers were last reproduced with Python 3.12.10, numpy 2.5.3, pandas 3.0.6, scipy 1.18.1,
scikit-learn 1.9.1 and matplotlib 3.11.2.

- **`score`** takes about 25 minutes on a laptop. It checks the hashes of its three inputs against the frozen file
  and stops if one changed. It rewrites
  `reports/model_vs_seeds_powered.md`, two `data/processed/powered_*_2010_2026.csv` files and the calibration
  figure. In the report, only the run time and code revision should change. Some round
  probabilities can differ in the last digit, by at most 2e-16. On macOS and Linux the report comes back
  with LF line endings (the committed copy has CRLF), fonts in the figure can differ, and `p_ridge` and `p_madness`
  can move by about 3e-12 (`p_frozen` by 1e-16).
- **`--check`** must print `CHECK PASS`. It means the bracket math reproduces the saved 2026 game and round
  probabilities to 1e-12.
- **Never run `run_powered_comparison.py select`.** The model choice is frozen, and running it again would be a second
  look at the test data. The script refuses, because the frozen file is protected in `src/frozen_inputs.py`.

## Frozen inputs

[src/frozen_inputs.py](../src/frozen_inputs.py) holds the sha256 of each frozen file. Every writer of a training CSV
goes through `write_csv`, which refuses those paths, and `tests/test_frozen_inputs.py` fails if one changes.

| Input | Where it came from | Can it be rebuilt? |
|---|---|---|
| `data/processed/cbb_training_clean.csv` | 2008 to 2025 rows from the March 2026 build, with 2026 added by `scripts/data/ingest_2026.py` ([manifest](../data/raw/torvik_2026/MANIFEST.md)) | **No.** Torvik's site serves today's tables, not the March ones, and in September 2026 it refused scripts |
| `data/raw/tournament_games.csv` | Torvik's `YYYY_super_sked.json`, 2008 to 2026 | Re-fetch with `scripts/data/fetch_tournament_games.py`, which writes to `data/raw/refetch/<date>/` for a comparison |
| `data/raw/seed_history_games.csv` | Sports Reference, 1985 to 2007 | Re-fetch with `scripts/data/fetch_seed_history.py`, same folder rule |
| `data/raw/torvik_2026/selection_sunday_bracket_2026.csv` | The official 2026 bracket, from Wikipedia | Yes, from the files in that folder |
| `data/external/torvik_2026_selection_sunday/` | Torvik tables through Selection Sunday 2025 and 2026, for `scripts/sensitivity_2026_inputs.py` | Archived copy |

## Notes on the source data

- The 2026 regular-season export is dated March 5, 2026, before the conference tournaments. Teams that year are a few
  games short of other years. The powered report measures the effect.
- Older rows come from Torvik's tables as served when they were pulled, years after each season. They may carry rating
  revisions a forecaster at the time did not have.
- Two reports from September 29, 2026 ([model_optimization_20260929.md](../reports/archive/model_optimization_20260929.md)
  and [bracket_simulation_2025.md](../reports/archive/bracket_simulation_2025.md)) used an earlier training file that was
  not kept. Their numbers stand as recorded.

## The original pipeline

The project began as a model of the round each team reached: one general linear model plus 14 models for groups of
seeds, chosen by leave-one-out resampling ([src/pipelines/madness.py](../src/pipelines/madness.py), with an R twin). It
is kept for the topic studies and the raw-data build.

```bash
python scripts/run_pipeline.py              # data build and models, date-tagged outputs only
python scripts/run_pipeline.py --prep-raw   # rebuild data/raw/assembled/ from the per-year CSVs
Rscript scripts/install_deps.R && Rscript scripts/run_pipeline.R
```

Settings are in [configs/default.yaml](../configs/default.yaml). Sources and rate limits are in
[data_sources.md](data_sources.md), and naming rules in [naming_conventions.md](naming_conventions.md).
