# Data

| Folder | What it holds |
|---|---|
| [raw/](raw/README.md) | Source tables, and the assembled team tables built from them |
| [processed/](processed/README.md) | The frozen training file, model predictions and topic samples |
| [external/](external/README.md) | Files from outside the main pipeline: game model inputs, archived ratings and forecasts, optional and older tables |
| `interim/` | Working files of `run_game_model.py backtest` and `run_powered_comparison.py score`. Created when needed, not committed |

## How the files connect

```
raw/ source tables and team-history cache
  -> enrich_team_history_cache.py        -> raw/team_history_cache_enriched.csv
  -> recompile_all_trank_team_tables.py  -> raw/assembled/all_trank_team_tables.csv and its tournament subset
  -> run_pipeline.py                     -> processed/cbbtrainingdata_YYYYMMDD.csv
                                         -> processed/cbb_training_clean_YYYYMMDD.csv
```

The frozen `processed/cbb_training_clean.csv` is not a pipeline output. It is the March 2026 build with 2026 added by
`scripts/data/ingest_2026.py`, and it cannot be rebuilt. `src/frozen_inputs.py` holds its hash. See
[Frozen inputs](../docs/reproducibility.md#frozen-inputs).

Full join diagram: [docs/data_lineage.md](../docs/data_lineage.md). Sources and rate limits:
[docs/data_sources.md](../docs/data_sources.md).
