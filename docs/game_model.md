# Game model

The game model gives the probability that each team wins a Division I men's game played between mid-January and
Selection Sunday. It is a regularized logistic regression with no intercept, so swapping the two teams gives
exactly one minus the probability. NCAA tournament odds in this repository come from the separate bracket model, `log5`.

## Inputs

| Input | What it is | Timing rule |
|---|---|---|
| 15 published rankings | Rankings from the Massey collection in Kaggle's files, including KenPom (`POM`), T-Rank (`TRK`) and Massey (`MAS`). Each covers at least 95% of the late-season games in every season from 2015 to 2026 | The latest list dated on or before game day, at most 14 days old |
| Scoring rating | Scoring margin per 100 possessions, adjusted for opponent and home court by ridge regression | Refitted for each game day from that season's earlier games |
| Home court | +1 at home, 0 at a neutral site, -1 away | Known before the game |

Each rank becomes a z-score: about +2.8 for the best team, 0 for the middle team and -2.8 for the worst. That puts
rankings of different lengths on one scale. The model uses the difference between the two teams. It uses no
injuries, lineups, travel or betting lines.

In the scoring rating, older games count less. The half-life and the ridge penalty are picked from a small grid
on earlier seasons. For 2027 they are 60 days and 5.

## Fitting

- Training games are late-season games from 2015 on, without 2020, where all 15 rankings cover both teams.
- To forecast a season, the weights, the half-life and both penalties come from earlier seasons only. The list of
  15 rankings was set once, by coverage from 2015 to 2026.
- The penalty on the logistic regression (`C`) is chosen the same way from 0.01, 0.1 and 1.
- For March 14, 2025, Kaggle's file marks no game as neutral, although conference tournament games that day are
  normally at neutral sites. That covers 38 of the 30,778 training games for 2027.
- The 15 rankings move together, so a single weight does not show how much a ranking matters. Some weights are
  negative, KenPom's included, because the other rankings and the scoring rating carry the same information.

## Results

Against T-Rank's pregame probabilities, the model had a lower log loss in all nine seasons from 2016 to 2025
(2020 is left out): [reports/game_model_vs_trank.md](../reports/game_model_vs_trank.md). The design was chosen on
those seasons and 2026, and each season's weights come from earlier ones.

## The 2027 test

The weights for 2027 are fixed in [models/game_model_2027.json](../models/game_model_2027.json). They were fitted
on 30,778 games from 2015 to 2026. After the season, the model will be scored once, by log loss on the late-season
games, against a second model that uses only KenPom's ranking and home court. That second model was fitted here on the
same games (weights 1.2249 and 0.4708).

The 95% interval is the difference plus or minus 0.0055, set in advance from how much the gap varied between past
seasons. The result stands whichever way it goes: confirmed if the whole interval favors the game model, withdrawn if
the whole interval favors the KenPom model, and otherwise not confirmed. One season has 48% power for a gain of
0.0054, the game model's average lead over the KenPom model from 2016 to 2026.

A ranking that covers under 95% of the 2027 games is dropped, and the blend is refitted on the same training games. The
test is not run if KenPom's ranking is dropped, if fewer than 10 rankings remain, or if Kaggle has no complete
release by December 31, 2027.

## Run it

```bash
python scripts/run_game_model.py backtest   # forecasts for every season, about 12 minutes
python scripts/run_game_model.py compare    # scores against T-Rank, written to reports/game_model/
python scripts/run_game_model.py fit        # refit the 2027 weights and check them against the saved file
```

Kaggle's files and the T-Rank files before 2026 are not included.
[data/external/kaggle/README.md](../data/external/kaggle/README.md) and
[data/external/trank_pregame/README.md](../data/external/trank_pregame/README.md) list what to download and where
to put it. The code is in `src/game_model/`.
