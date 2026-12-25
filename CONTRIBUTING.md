# Working in this repository

These rules keep the published results trustworthy. They apply to every change.

## Rules that protect the results

- **Never run `python scripts/run_powered_comparison.py select`.** The bracket model's selection is frozen, and a
  rerun is a second look at the test data.
- **Never write a frozen input.** [src/frozen_inputs.py](src/frozen_inputs.py) lists them with their hashes. Write
  training CSVs through `write_csv` from that module, and send new builds and re-fetches to date-tagged paths.
  `tests/test_frozen_inputs.py` fails if a frozen file changes.
- **Treat `data/processed/cbb_training_clean.csv` as source data.** It cannot be rebuilt from Torvik's live site.
- **The 2027 game model weights are fixed.** `models/game_model_2027.json` does not change before the 2027 test is
  scored.
- **Label timing honestly.** Scores computed after the games are retrospective. `powered_round_probabilities_2010_2026.csv`
  is post-First-Four.
- **Claim only what a test supports.** The bracket model's edge over seeds is not established, and nothing here is a
  betting edge. Say what a result was compared with and who built it.
- **Correct a frozen or generated report with a dated entry in `reports/ERRATA.md`** that names the file and line.
  Create that file for the first entry. The report itself stays as it was.
- **Test a new model idea with a plan written first,** using only earlier seasons to forecast later ones, and write its
  outputs to new files.

## Data

- Leave out 2020. There was no NCAA tournament.
- Respect Torvik's rate limits and use the documented bulk files ([docs/data_sources.md](docs/data_sources.md)).
- Do not commit Kaggle's files, more T-Rank season files, or anything new built from them game by game.
- Missing optional columns, such as effective height and talent, are filled with 0.

## Code

- Python 3.12. Install with `pip install -r requirements-dev.txt`, then run `pytest` and `ruff check .` from the root.
  Both run on pull requests and on pushes to main.
- Data frames, scripts and folders use `snake_case`. More in [docs/naming_conventions.md](docs/naming_conventions.md).
- Settings live in [configs/default.yaml](configs/default.yaml).
- In charts, a marker for a past champion uses that season's numbers, not the team's current ones.

## Where things are

| Path | What it holds |
|---|---|
| `scripts/run_game_model.py`, `src/game_model/` | Game model: backtest, comparison with T-Rank, 2027 weights |
| `scripts/run_powered_comparison.py` | Bracket model test (`score` only) |
| `scripts/predict_selection_sunday.py` | Bracket odds from a Selection Sunday or 64-team field |
| `src/frozen_inputs.py` | Hashes of frozen files and the guarded `write_csv` |
| `src/pipelines/madness.py` | Original pipeline and training-data build |
| `docs/reproducibility.md` | What each command writes and how to confirm a match |
