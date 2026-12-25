# Kaggle files for the game model

`scripts/run_game_model.py` reads five files from the Kaggle competition
[March Machine Learning Mania 2026](https://www.kaggle.com/competitions/march-machine-learning-mania-2026).
Join the competition, accept its rules, and download the data from its Data tab. Put these files in this folder:

| File | Used for |
|---|---|
| `MRegularSeasonDetailedResults.csv` | results, venues and box scores |
| `MMasseyOrdinals.csv` | the 15 published rankings |
| `MTeams.csv` | team names, to match T-Rank |
| `MTeamSpellings.csv` | other spellings of team names, to match T-Rank |
| `MSeasons.csv` | the date of day 0 in each season, to match T-Rank |

`backtest` and `fit` need only the first two. `--kaggle-dir` points the script at another folder.

The published results use the March 2026 release of these files. A later release may hold corrected results and
give slightly different numbers. [SHA256SUMS](SHA256SUMS) lists the hashes, and `sha256sum -c SHA256SUMS` in this
folder checks yours.

Kaggle's rules decide who may use the data, so the files are not copied here and git ignores them.
