# External data

| Folder or file | What it is |
|---|---|
| [kaggle/](kaggle/README.md), [trank_pregame/](trank_pregame/README.md) | Game model inputs. They cannot be shared here, so each folder lists what to download |
| `torvik_2026_selection_sunday/` | Torvik team tables through Selection Sunday 2025 and 2026, used by `scripts/sensitivity_2026_inputs.py` |
| `trevor_2024_predictions_20240318.csv`, `trevor_2025_predictions_20250319.csv` | Round forecasts saved before the 2024 tournament and before the 2025 Round of 64, with manifests. Scored in the bracket model report |
| `team_logos/` | Team logos for the 2026 field charts |
| `sources/` | Team tables from [fetch_team_tables.py](../../scripts/data/fetch_team_tables.py), an alternative to `data/raw/sources/` |
| `templates/` | `bracket_template.csv` shows the format for `run_pipeline.py --bracket`. `temp_2025_teams.csv` was the input of a one-time 2025 coach pull |
| `legacy/` | Older coach-experience files. The current columns come from `data/raw/team_history_cache_enriched.csv`. See [COACH_FETCH_README.md](COACH_FETCH_README.md) |
| `tests/` | Small Connecticut samples from early checks. No script or test reads them |

The original pipeline runs without the optional tables and fills missing columns with 0. Where to get each file:
[docs/data_sources.md](../../docs/data_sources.md).
