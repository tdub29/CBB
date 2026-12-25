# Raw data

Source tables and the team tables assembled from them. Join diagram: [docs/data_lineage.md](../../docs/data_lineage.md).

## Sources

| Path | What it is |
|---|---|
| `sources/trank_team_table_data08.csv` to `trank_team_table_data25.csv` | Bart Torvik regular-season team tables, one per year, no 2020 |
| `trank_team_table_data2026.csv` | The same table for 2026, exported March 5, 2026 |
| `trank_postseason/*.csv` | Bart Torvik postseason team tables |
| `team_history_cache.csv` | Coach, seed, finish and conference per team and year, from [populate_team_history_cache.py](../../scripts/data/populate_team_history_cache.py) |
| `tournament_games.csv`, `seed_history_games.csv` and their manifests | Tournament games from Torvik (2008 to 2026) and Sports Reference (1985 to 2007). **Frozen** |
| `player_stats/` | Player season stats per year, plus 2026 player heights |
| `torvik_2026/` | The 2026 season: schedule, results and Selection Sunday bracket. See its [manifest](torvik_2026/MANIFEST.md) |
| `2026_expected_seeds_update.csv`, `2026 expected seeds.xlsx` | 2026 seeds, now the actual ones |

## Built from the sources

| Path | What it is |
|---|---|
| `trank_postseason_final.csv` | All postseason tables in one file, no header |
| `team_history_cache_enriched.csv` | The cache plus four coach-experience columns, from [enrich_team_history_cache.py](../../scripts/data/enrich_team_history_cache.py) |
| `assembled/all_trank_team_tables.csv` | Final team table, one row per team and year, from [recompile_all_trank_team_tables.py](../../scripts/data/recompile_all_trank_team_tables.py) |
| `assembled/all_trank_team_tables_tournament.csv` | The same table, NCAA tournament teams only |
| `assembled/trank_team_table_data2026_enriched.csv` | 2026 rows as of March 2026, before seeds and results |

To rebuild the assembled tables: `python scripts/run_pipeline.py --prep-raw`.

## Kept for reference

| Path | What it is |
|---|---|
| `all_trank_team_tables_recompiled.csv` | Earlier copy of the final table, before 2026 was added |
| `pipeline_runs/` | March 2026 pipeline pulls, read by [rebuild_from_raw.py](../../scripts/data/rebuild_from_raw.py) |
| `samples/` | One saved T-Rank page, from [inspect_trank_page.py](../../scripts/archive/inspect_trank_page.py) |
| `validation/` | Saved counts from earlier data checks |

`_staging/` and `refetch/` appear only when a script needs them.
