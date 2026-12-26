# NCAA men's basketball forecasting

[![tests](https://github.com/tdub29/CBB/actions/workflows/tests.yml/badge.svg)](https://github.com/tdub29/CBB/actions/workflows/tests.yml)

Win probabilities for Division I men's basketball from two models: one for late-season games and one for the NCAA
tournament bracket.

| Model | Forecasts | Built from | Tested on |
|---|---|---|---|
| **Game model** | Single games, mid-January to Selection Sunday | 15 published rankings, a scoring rating built here and home court | 24,197 games in nine seasons, 2016 to 2025 without 2020. Lower log loss than Bart Torvik's [T-Rank](https://barttorvik.com) in every season, 0.5617 against 0.5658 overall |
| **Bracket model** | NCAA tournament games and each team's odds by round | Torvik's Barthag rating and the `log5` formula, with no fitted parameters | 377 NCAA tournament games, 2021 to 2026 ([scores](reports/model_vs_seeds_powered.md)) |

## Game model against T-Rank

![Log loss of the game model minus T-Rank for each season from 2016 to 2026, without 2020. Every season is below zero, which favors the game model. The average for 2016 to 2025 is -0.0040.](reports/figures/game_model_vs_trank.png)

In a walk-forward backtest, the game model had a lower log loss than T-Rank's pregame win probabilities in all nine
seasons from 2016 to 2025 (2020 is left out). Lower is better. The average difference is -0.0040 per game, or 0.7%,
with a 95% interval of -0.0067 to -0.0014. Adding 2026, which was scored first, gives -0.0039 over ten seasons.

**How it was tested.** Each season's weights come from earlier seasons only. Every ranking is dated no later than
game day, and every result comes from an earlier day. The model's design was chosen on these same seasons, 2026
included. The 2027 season is a separate test: the weights are already fixed in
[models/game_model_2027.json](models/game_model_2027.json) and will be scored once, against a model that uses only
KenPom's ranking and home court ([plan](docs/game_model.md#the-2027-test)).

**How it works.** A regularized logistic regression combines three things into one win probability
([details](docs/game_model.md)):

1. **Fifteen published rankings**, including KenPom, Massey and T-Rank's own, in their latest version by game day.
2. **A scoring rating built here**: scoring margin per 100 possessions, adjusted for opponent and home court,
   with recent games counting more. It is refitted for every game day.
3. **Home court.**

Season-by-season scores and checks: [reports/game_model_vs_trank.md](reports/game_model_vs_trank.md).

## Bracket model

The bracket model is `log5` on Torvik's Barthag rating. It turns two team ratings into a win probability and gives
every team's odds of reaching each round. For a 68-team field, it weights each First Four slot by its play-in odds.
The choice of model is frozen in [reports/model_selection_frozen.json](reports/model_selection_frozen.json).

Test plan, scores and calibration: [reports/model_vs_seeds_powered.md](reports/model_vs_seeds_powered.md).

## Which team traits matter beyond the seed

![Rank correlation of 12 team statistics with NCAA tournament finish, for all teams and for teams on the same seed line. On the same seed line, only the overall rating and offensive efficiency clear the correction for multiple tests.](reports/figures/team_traits_vs_finish.png)

Most statistics that track tournament success mainly track seed. Two go further. Among teams on the same seed
line, those with a better overall rating or a better offense tended to go deeper. The average rank correlations are
0.14 and 0.11, the only two of the 12 that clear a correction for all 108 tests run
([numbers](reports/robustness/team_traits_vs_finish.csv)).

Eight topic studies cover experience, free throws, rebounding, size, schedule strength, tempo, three-point shooting
and turnovers: [results by topic](reports/README.md) and
[checks across topics](reports/robustness/robustness_summary.md).

## Run it

Python 3.12, from the project root:

```bash
python -m venv .venv
source .venv/bin/activate    # Windows PowerShell: .venv\Scripts\Activate.ps1
python -m pip install -r requirements-dev.txt
python -m pytest

# Bracket model: reproduce the 2021 to 2026 scores (about 25 minutes), then the 2026 bracket odds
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

## License

The [MIT License](LICENSE) covers the code and documentation. It does not cover the data, which comes from the
sources above, or the team logos, which belong to their schools.

More projects and contact details: [twhite.dev](https://twhite.dev).
