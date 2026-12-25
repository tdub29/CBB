# Game model against Bart Torvik's T-Rank, 2016 to 2025

**The game model had the lower log loss in all nine seasons.** Over 24,197 late-season games, its win
probabilities scored better than the pregame win percentages saved by Bart Torvik's T-Rank for the same games. The
comparison is a walk-forward backtest, and the model's design was chosen on the same seasons.

![Log loss of the game model minus T-Rank for each season from 2016 to 2026, with 95% intervals](figures/game_model_vs_trank.png)

| Nine seasons, 24,197 games | Game model | T-Rank | Difference | 95% interval | p | Seasons ahead |
|---|---:|---:|---:|---|---:|---:|
| Log loss per game | 0.5617 | 0.5658 | -0.0040 | -0.0067 to -0.0014 | 0.004 | 9 of 9 |
| Brier score | 0.1912 | 0.1928 | -0.0016 | -0.0026 to -0.0006 | 0.008 | 8 of 9 |

Lower is better, so a negative difference favors the game model. The gap is 0.7% of T-Rank's log loss. Figures
are rounded one by one, so columns may not subtract exactly.

2026 was scored first, on its own. The design was chosen on that season too. With 2026 added, the difference is
-0.0039 (-0.0062 to -0.0015) over ten seasons and 26,903 games.

## Season by season

| Season | Games | Game model | T-Rank | Difference | 95% interval for that season alone |
|---|---:|---:|---:|---:|---|
| 2016 | 2,694 | 0.5629 | 0.5646 | -0.0018 | -0.0080 to +0.0044 |
| 2017 | 2,718 | 0.5545 | 0.5571 | -0.0027 | -0.0077 to +0.0023 |
| 2018 | 2,742 | 0.5568 | 0.5597 | -0.0029 | -0.0105 to +0.0047 |
| 2019 | 2,667 | 0.5601 | 0.5685 | -0.0084 | -0.0149 to -0.0019 |
| 2021 | 2,215 | 0.5819 | 0.5822 | -0.0002 | -0.0081 to +0.0076 |
| 2022 | 2,945 | 0.5494 | 0.5602 | -0.0108 | -0.0205 to -0.0010 |
| 2023 | 2,812 | 0.5620 | 0.5637 | -0.0017 | -0.0098 to +0.0064 |
| 2024 | 2,726 | 0.5721 | 0.5767 | -0.0046 | -0.0096 to +0.0005 |
| 2025 | 2,678 | 0.5559 | 0.5593 | -0.0033 | -0.0095 to +0.0028 |
| 2026, scored first | 2,706 | 0.5874 | 0.5896 | -0.0022 | -0.0091 to +0.0047 |

Taken alone, 2019 and 2022 have intervals below zero. Brier scores by season are in
[season_comparison.csv](game_model/season_comparison.csv), and every pooled figure is in
[summary.json](game_model/summary.json).

## How it was scored

- **Games.** Regular-season and conference-tournament games from mid-January to Selection Sunday. The 2020
  season is left out, as in every test here, because it had no NCAA tournament. The same games are scored for both
  forecasts, 96% of those the model covers. Most of the others (822 of 1,017) involve seven schools whose T-Rank
  names the matching rule missed. The rest have a different venue (115), date (72) or final score (8) in the two
  files.
- **Order.** 2026 was scored first. The method for the nine earlier seasons was then written down before any of them
  was scored against T-Rank.
- **Game model.** Each season is forecast with weights fitted on earlier seasons, and each game with rankings
  dated no later than game day and results from earlier days. The forecasts were computed in December 2026 from
  those dated inputs. Neither source has a clock time, so the two forecasts are matched by date.
- **Rankings.** The 15 are those that cover at least 95% of late-season games in every season from 2015 to 2026.
  T-Rank's own ranking is one of them. T-Rank's line has fresher inputs than those rankings, by about four days.
- **T-Rank.** The win percentage saved in T-Rank's season file. It is a whole number, and the two saved values
  of 100% are read as 99.5%. In every season, the ranks saved with each line reflect the teams' previous games and not
  the game being forecast.
- **Interval and p.** Each season gives one number, its average difference per game, and seasons count equally.
  The interval is a t interval over those numbers, and p comes from flipping their signs in every combination.
  With nine seasons on one side, 0.004 is the smallest p possible. A single season's interval is the widest of
  three that let games on the same day, in the same week or with a shared team move together.
- **Second build.** All pooled and season scores were rebuilt from the raw files with separate code, within this
  project, and matched to six decimals.

## Checks

All four were planned before scoring.

| Log loss, game model minus T-Rank | Difference | 95% interval | p | Seasons ahead |
|---|---:|---|---:|---:|
| 2026 added: ten seasons, 26,903 games | -0.0039 | -0.0062 to -0.0015 | 0.002 | 10 of 10 |
| Games with unmatched school names or a different venue added | -0.0042 | -0.0072 to -0.0012 | 0.008 | 8 of 9, all but 2021 |
| T-Rank's percentage unrounded where possible, in 16,296 games | -0.0040 | -0.0066 to -0.0014 | 0.004 | 9 of 9 |
| 2016 to 2018 left out (T-Rank's saved lines were probably recomputed later) | -0.0048 | -0.0091 to -0.0006 | 0.031 | 6 of 6 |

Looked at after scoring, on the same nine seasons:

- **The gap needs both parts of the model.** Against the same T-Rank probabilities, KenPom's ranking alone
  scores +0.0014, KenPom's with the scoring rating 0.0000, and the 15 rankings alone -0.0021
  (-0.0050 to +0.0008). None of these is a clear difference.
- **It does not come only from a few games.** The two forecasts differ by more than 10 points in 9% of games, which
  supply 43% of the gap. On the other games it is -0.0026 (-0.0038 to -0.0013).
- **It does not come only from two seasons.** 2019 and 2022 supply 53% of the gap. Without them it is -0.0025
  (-0.0037 to -0.0012).
- **No sign that later results leaked in.** The rankings show no trace of games from the day they are dated or
  later, and the scoring rating stops at the day before. The gap is larger on days when a ranking is dated: -0.0069
  on 3,471 games, against -0.0036 on the rest. With only rankings dated before game day it is -0.0039 overall.

How the model works and the 2027 test: [docs/game_model.md](../docs/game_model.md).
