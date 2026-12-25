# Results

## Model tests

| Report | Question | Answer |
|---|---|---|
| [game_model_vs_trank.md](game_model_vs_trank.md) | Does the game model forecast late-season games better than Bart Torvik's T-Rank? | Lower log loss in all ten seasons, by a small margin |
| [model_vs_seeds_powered.md](model_vs_seeds_powered.md) | Does the `log5` bracket model beat past win rates for each seed pairing? | Not established: Brier -0.0059, 95% interval -0.0123 to +0.0004, 377 games |

[model_selection_frozen.json](model_selection_frozen.json) is the frozen record of how the bracket model was chosen.
The bracket report names two fetch scripts by their earlier location. They are now in `scripts/data/`.

## Topic studies

Each study asks whether a team trait goes with a deeper tournament run. "Within seed" is the rank correlation after
comparing each team only with others on its seed line, 2008 to 2025. A positive number means teams with more of the
trait finished deeper. These describe past results and are not forecasts.

| Topic | Trait | Within seed | Summary |
|---|---|---|---|
| Experience | More experienced players | +0.030 | [Players](topics/experience/player_exp_vs_finish_pooled_summary.md) |
| Experience | Coach's tournament games in the past five years, 2013 on | +0.101 | [Coaches](topics/experience/coach_experience_vs_march_summary.md) |
| Free throws | Free throw rate | -0.075 | [Free throws](topics/free_throw_rate/free_throw_rate_vs_finish_pooled_summary.md) |
| Rebounding | Offensive rebounding rate | +0.048 | [Rebounding](topics/rebounding/rebounding_vs_finish_pooled_summary.md) |
| Size | Effective height | -0.008 | [Size](topics/size/size_vs_finish_pooled_summary.md) |
| Schedule strength | Elite SOS | +0.061 | [Schedule](topics/sos/sos_vs_finish_pooled_summary.md) |
| Tempo | Adjusted tempo | -0.030 | [Tempo](topics/tempo/tempo_vs_finish_pooled_summary.md) |
| Three-point shooting | Three-point percentage | -0.004 | [Threes](topics/three_point/three_point_vs_finish_pooled_summary.md) |
| Turnovers | Fewer turnovers on offense | +0.065 | [Turnovers](topics/turnovers/turnovers_vs_finish_pooled_summary.md) |

Each topic folder also has breakdowns by year, seed group and era, a table for the 2026 field, and a `figures/`
folder. The 2026 field tables use the bracket projected in March 2026, not the final one.

## Which patterns hold up

[robustness/robustness_summary.md](robustness/robustness_summary.md) adds intervals, permutation tests and a
multiple-comparison correction. None of the 131 seed-group correlations and none of the 32 conference effects survive
the pooled correction. Schedule strength within seed is borderline (95% interval -0.001 to +0.123).

[robustness/team_traits_vs_finish.csv](robustness/team_traits_vs_finish.csv) holds the front-page chart: 12 statistics
before and after accounting for seed. It averages the yearly correlations through 2026, so its values differ a little
from the pooled ones above. Only the overall rating and offensive efficiency clear a correction for all 108 tests run
(27 statistics, through 2025 and through 2026, with and without seed).

## Also here

- [archive/](archive/README.md): dated audits, reports on older models and screenshots of March 2026 posts.
