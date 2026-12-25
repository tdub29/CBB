# NCAA men's basketball forecasting

[![tests](https://github.com/tdub29/CBB/actions/workflows/tests.yml/badge.svg)](https://github.com/tdub29/CBB/actions/workflows/tests.yml)

Win probabilities for Division I men's basketball: one model for late-season games and one for the NCAA
tournament bracket. The game model is scored against Bart Torvik's T-Rank, and the bracket model against past win
rates for each seed pairing.

| Model | Forecasts | Compared with | Result |
|---|---|---|---|
| **Game model** | Single games, mid-January to Selection Sunday | Pregame win probabilities from Bart Torvik's [T-Rank](https://barttorvik.com) | Lower log loss in all ten seasons (2016 to 2026, without 2020): 0.5643 against 0.5682 over 26,903 games. Difference -0.0039, 95% interval -0.0062 to -0.0015 |
| **Bracket model** | NCAA tournament games and each team's odds by round | Past win rates for each seed pairing | No clear difference over 377 games: Brier score difference -0.0059, 95% interval -0.0123 to +0.0004 |

Lower log loss and Brier scores are better. Both results look back at past seasons, and neither is a betting edge.

## Game model against T-Rank

![Log loss of the game model minus T-Rank for each season from 2016 to 2026, without 2020. All ten seasons are below zero, which favors the game model, and the average is -0.0039.](reports/figures/game_model_vs_trank.png)

Every forecast uses rankings dated no later than game day and results from earlier days. Each season's weights
come from earlier seasons. Three limits matter when reading the chart:

- **It is a look back.** The same seasons helped choose the model's design. The next test uses the 2027 season,
  with weights already fixed in [models/game_model_2027.json](models/game_model_2027.json). It compares the model
  with KenPom's ranking, not T-Rank, and has about a 48% chance of confirming the past gain
  ([plan](docs/game_model.md#the-2027-test)).
- **The two forecasts are related.** T-Rank's ranking is one of the 15 rankings the model blends.
- **The gap is small and seasonal.** It is 0.7% of T-Rank's log loss, on January to March games only.

Season-by-season scores, checks and limits: [reports/game_model_vs_trank.md](reports/game_model_vs_trank.md).

**How it works.** A regularized logistic regression combines three things into one win probability
([details](docs/game_model.md)):

1. **Fifteen published rankings**, including KenPom, T-Rank and Massey, in their latest version by game day.
2. **A scoring rating built here**: scoring margin per 100 possessions, adjusted for opponent and home court,
   with recent games counting more. It is refitted for every game day.
3. **Home court.**

## Bracket model

The bracket model is `log5` on Torvik's Barthag rating. It turns two team ratings into a win probability, has
no fitted parameters, and gives every team's odds of reaching each round. It was chosen on the 2010 to 2019
tournaments and frozen before it was scored on 2021 to 2026.

![Brier score of the bracket model minus seed-pair win rates for each tournament from 2021 to 2026. Four of six favor the bracket model. The average is -0.0059 and its 95% interval includes zero.](reports/figures/bracket_model_vs_seeds.png)

**Its edge over seeds is not established.** It scored better in four of six tournaments, but the interval for all
six includes zero. Six tournaments are a small sample: if the true edge were 0.005, the size set in advance as
meaningful, this test would detect it only 15% of the time. The years were also not fully unseen, because an
earlier model built on the same rating had been scored on 2021 to 2025. Full test:
[reports/model_vs_seeds_powered.md](reports/model_vs_seeds_powered.md).

## Which team traits matter beyond the seed

![Rank correlation of 12 team statistics with NCAA tournament finish, for all teams and for teams on the same seed line. On the same seed line, only the overall rating and offensive efficiency clear the correction for multiple tests.](reports/figures/team_traits_vs_finish.png)

Most statistics that track tournament success mainly track seed. Among teams on the same seed line, only the
overall rating and offensive efficiency clear a correction for all 108 tests run, and both links are weak (average
rank correlations of 0.14 and 0.11). Eight topic studies cover experience, free throws, rebounding, size, schedule
strength, tempo, three-point shooting and turnovers: [results by topic](reports/README.md),
[checks across topics](reports/robustness/robustness_summary.md) and the
[numbers behind this chart](reports/robustness/team_traits_vs_finish.csv).

## Run it

Python 3.12, from the project root:

```bash
python -m venv .venv
source .venv/bin/activate    # Windows PowerShell: .venv\Scripts\Activate.ps1
python -m pip install -r requirements-dev.txt
python -m pytest

# Bracket model: reproduce the test against seeds, then the 2026 bracket odds
python scripts/run_powered_comparison.py score
python scripts/predict_selection_sunday.py --year 2026 --check --bracket data/raw/torvik_2026/selection_sunday_bracket_2026.csv --semis East-South,West-Midwest

# Game model: needs the Kaggle and T-Rank files listed in data/external/
python scripts/run_game_model.py backtest
python scripts/run_game_model.py compare
```

What each command writes, which inputs are frozen and how to confirm a match:
[docs/reproducibility.md](docs/reproducibility.md).

## Repository layout

```
configs/      year range, paths and settings
data/         raw tables, external files and model inputs, each folder with its own README
docs/         method, data sources, data lineage and reproduction notes
models/       fixed weights for the 2027 season
reports/      results: model tests, topic studies, robustness checks and figures
scripts/      commands to run; topics/ and data/ hold the study and data-build scripts
src/          game_model/, models/ (bracket), pipelines/, visualization/
tests/        pytest suite, run on pull requests and on main
```

## Data and credits

- **Bart Torvik**, [barttorvik.com](https://barttorvik.com): team ratings, schedules and T-Rank's pregame probabilities.
- **Kaggle**, [March Machine Learning Mania 2026](https://www.kaggle.com/competitions/march-machine-learning-mania-2026):
  results, box scores and the Massey collection of published rankings. Not redistributed here.
- **Sports Reference**: NCAA tournament games, 1985 to 2007.

Team logos belong to their schools. More projects and contact details: [twhite.dev](https://twhite.dev).
