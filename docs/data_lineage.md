# Data lineage

How the raw files are joined into `all_trank_team_tables.csv`, the team table behind the topic studies and the
original pipeline.

## Run order

```bash
# 1. Fetch team tables per year (rare)
python scripts/data/fetch_team_tables.py

# 2. Fetch coach, seed and finish for each team (rare)
python scripts/data/populate_team_history_cache.py

# 3. Add coach tournament experience to the cache
python scripts/data/enrich_team_history_cache.py

# 4. Join everything into the final tables
python scripts/data/recompile_all_trank_team_tables.py
```

`python scripts/run_pipeline.py --prep-raw` runs steps 3 and 4 together. The 2026 season was added by
`scripts/data/ingest_2026.py` and checked by `scripts/data/qa_2026_data.py`
([manifest](../data/raw/torvik_2026/MANIFEST.md)).

## Diagram

```mermaid
flowchart TD
    A1["data/raw/sources/trank_team_table_data08..25.csv
    regular-season team tables, 17 years"]
    A4["data/raw/trank_team_table_data2026.csv
    2026 team table"]
    A2["data/raw/trank_postseason/*.csv
    postseason team tables"]
    A3["data/raw/team_history_cache.csv
    coach, seed, finish, conference"]
    A5["data/raw/torvik_2026/
    2026 results and postseason records"]
    B2["trank_postseason_final.csv"]
    B3["team_history_cache_enriched.csv
    adds four coach-experience columns"]
    C1["assembled/all_trank_team_tables.csv
    6,336 rows, 50 columns"]
    E1["assembled/all_trank_team_tables_tournament.csv
    1,215 rows"]

    A1 --> C1
    A4 --> C1
    A2 -->|"stack"| B2
    B2 -->|"postseason record, by team and year"| C1
    A5 -->|"2026 postseason record"| C1
    A3 -->|"enrich_team_history_cache.py"| B3
    B3 -->|"by team and year"| C1
    C1 -->|"keep rows with a finish"| E1
```

## Tables

| File | Rows | Columns |
|---|---|---|
| `trank_team_table_data08.csv` to `trank_team_table_data25.csv` | about 340 to 365 each | 40, no header |
| `trank_postseason_final.csv` | 5,971 | 40, no header |
| `team_history_cache.csv` | 6,689 | 24 |
| `team_history_cache_enriched.csv` | 6,689 | 28 |
| `all_trank_team_tables.csv` | 6,336 | 50 |
| `all_trank_team_tables_tournament.csv` | 1,215 | 50 |

Every join is a left join on team and year, so each row of the regular-season tables is kept.

## Columns

Order of columns in `all_trank_team_tables.csv`:

```
Regular-season table:
  Team, Adj OE, Adj DE, Barthag, Record, Wins, Games,
  eFG, eFG D., FT Rate, FT Rate D, TOV%, TOV% D, O Reb%, Op OReb%,
  Raw T, 2P %, 2P % D., 3P %, 3P % D., Blk %, Blked %, Ast %, Op Ast %,
  3P Rate, 3P Rate D, Adj. T, Avg Hgt., Eff. Hgt., Exp., Year,
  PAKE, PASE, Talent, (blank), FT%, Op. FT%, PPP Off., PPP Def., Elite SOS
Postseason tables:
  Postseason rec
Team-history cache:
  coach, seed, finish, conf,
  coach_tourn_appearances_5y, coach_tourn_wins_5y, coach_tourn_losses_5y, coach_years_with_program
Computed when the tables are joined:
  conf_avg_barthag
```

## Checks

Each year should have 68 tournament teams (65 from 2008 to 2010, when there was one play-in game), and 64 once teams
that lost in the First Four are left out. To list seed lines with a team missing:

```bash
python scripts/data/check_missing_seeds.py
```
