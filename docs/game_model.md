# Game model

The game model gives the probability that each team wins a Division I men's game played between mid-January and
Selection Sunday. It is a regularized logistic regression with no intercept, so swapping the two teams gives
exactly one minus the probability.

## Inputs

| Input | What it is | Timing rule |
|---|---|---|
| 15 published rankings | Rankings from the Massey collection in Kaggle's files, including KenPom (`POM`), T-Rank (`TRK`) and Massey (`MAS`). Each covers at least 95% of the late-season games in every season from 2015 to 2026 | The latest list dated on or before game day, at most 14 days old |
| Scoring rating | Scoring margin per 100 possessions, adjusted for opponent and home court by ridge regression | Refitted for each game day from that season's earlier games |
| Home court | +1 at home, 0 at a neutral site, -1 away | Known before the game |

Each rank becomes a z-score: about +2.8 for the best team, 0 for the middle team and -2.8 for the worst. That puts
rankings of different lengths on one scale. The model uses the difference between the two teams.

In the scoring rating, older games count less. The half-life and the ridge penalty are picked from a small grid
on earlier seasons. For 2027 they are 60 days and 5.

## Fitting

- Training games are late-season games from 2015 on, without 2020, where all 15 rankings cover both teams.
- To forecast a season, every setting and weight comes from earlier seasons only.
- The penalty on the logistic regression (`C`) is chosen the same way from 0.01, 0.1 and 1.
- The 15 rankings move together, so a single weight does not show how much a ranking matters. Some weights are
  negative, KenPom's included, because the other rankings and the scoring rating carry the same information.

## Results

Against T-Rank's pregame probabilities, the model had a lower log loss in all ten seasons from 2016 to 2026
(2020 is left out): [reports/game_model_vs_trank.md](../reports/game_model_vs_trank.md). Those seasons also helped
choose the design, so the result is a look back.

## The 2027 test

The weights for 2027 are fixed in [models/game_model_2027.json](../models/game_model_2027.json). They were fitted
on 30,778 games from 2015 to 2026. After the season, the model will be scored once against KenPom's ranking on
the late-season games. The result stands whichever way it goes: confirmed if the 95% interval favors the model,
withdrawn if it favors KenPom, and otherwise not confirmed. Even if the past gain holds in full, one season has
only about a 48% chance of confirming it.

## Limits

- It is not the bracket model. NCAA tournament odds in this repository come from `log5`.
- It has not been tested on November and December games.
- It uses no injuries, lineups, travel or betting lines.
- For March 14, 2025, Kaggle's file marks no game as neutral, although conference tournament games that day are
  normally at neutral sites. That affects 38 of the 30,778 training games.

## Run it

```bash
python scripts/run_game_model.py backtest   # forecasts for every season, about 10 minutes
python scripts/run_game_model.py compare    # scores against T-Rank, written to reports/game_model/
python scripts/run_game_model.py fit        # refit the 2027 weights and check them against the saved file
```

Kaggle's files and the T-Rank files before 2026 are not included.
[data/external/kaggle/README.md](../data/external/kaggle/README.md) and
[data/external/trank_pregame/README.md](../data/external/trank_pregame/README.md) list what to download and where
to put it. The code is in `src/game_model/`.
