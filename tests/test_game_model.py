"""The game model on small made-up data: timing rules, symmetry, scoring and T-Rank matching."""

from __future__ import annotations

import csv
import json
from datetime import datetime

import numpy as np
import pandas as pd
import pytest

from src.game_model.data import ROOT
from src.game_model.evaluation import paired_season_test
from src.game_model.features import SYSTEMS, build_features
from src.game_model.model import C_GRID, best_c, walk_forward, win_probability
from src.game_model.ratings import RATING_GRID, RatingSettings, season_ratings
from src.game_model.trank import match_games, read_pregame_lines

SETTINGS = (RatingSettings(60, 5.0),)
RATING = SETTINGS[0].column
TEAMS = {"Duke": 1, "Kansas": 2, "Iowa": 3, "Queens": 4}


def make_games(rows: list[tuple]) -> pd.DataFrame:
    """Games from (day, A, B, margin, home)."""
    x = pd.DataFrame(rows, columns=["DayNum", "A", "B", "margin", "home"])
    return x.assign(Season=2016, y=x.margin.gt(0).astype(int))


def make_rankings(rows: list[tuple]) -> pd.DataFrame:
    """The same (day, team, rank) rows for every system."""
    return pd.concat([pd.DataFrame(rows, columns=["RankingDayNum", "TeamID", "OrdinalRank"]).assign(Season=2016, SystemName=s)
                      for s in SYSTEMS], ignore_index=True)


HISTORY = [(10, 1, 2, 20.0, 1), (20, 2, 3, 10.0, -1), (30, 1, 3, 15.0, 0), (75, 1, 2, 5.0, 1)]
RANKS = [(65, 1, 1), (65, 2, 2), (65, 3, 3)]


def test_same_day_and_later_information_never_reaches_a_forecast() -> None:
    before = build_features(make_games(HISTORY), make_rankings(RANKS), SETTINGS)
    game = before[before.DayNum.eq(75)].iloc[0]
    assert game.POM > 0 and game[RATING] > 0

    changed = [*HISTORY[:3], (75, 1, 2, -60.0, 1), (75, 3, 4, 50.0, 1), (80, 1, 3, -60.0, 1)]
    later_ranks = [(76, 1, 3), (76, 2, 1), (76, 3, 2)]
    after = build_features(make_games(changed), make_rankings(RANKS + later_ranks), SETTINGS)
    same_game = after[after.DayNum.eq(75) & after.A.eq(1)].iloc[0]
    columns = [*SYSTEMS, RATING, "home"]
    np.testing.assert_allclose(same_game[columns].astype(float), game[columns].astype(float), atol=1e-12)


def test_a_ranking_older_than_14_days_is_missing() -> None:
    games = make_games([*HISTORY[:3], (79, 1, 2, 5.0, 1), (80, 1, 2, 5.0, 1)])
    assert build_features(games, make_rankings(RANKS), SETTINGS).POM.isna().tolist() == [False, True]


def test_rating_ignores_later_games_and_weights_recent_ones_more() -> None:
    def rating(games: list[tuple], day: int) -> float:
        table = season_ratings(make_games(games), np.array([day]), SETTINGS)
        return table.set_index("TeamID")[RATING][1]

    warmup = [(5, 3, 4, 3.0, 1), (6, 3, 4, 3.0, -1)]
    split = [(10, 1, 2, -20.0, 0), (70, 1, 2, 20.0, 0)]
    assert rating([*warmup, *split], 70) < 0  # the win on day 70 is not known that morning
    assert rating([*warmup, *split], 71) > 0  # the newer win outweighs the older loss of the same size


def model_table(rng: np.random.Generator) -> pd.DataFrame:
    """Random features for five seasons, two of them before the model's first training season."""
    n, seasons = 80, np.repeat([2013, 2014, 2015, 2016, 2017], 80)
    names = [*SYSTEMS, *(s.column for s in RATING_GRID)]
    table = pd.DataFrame(rng.normal(size=(len(seasons), len(names))), columns=names)
    return table.assign(Season=seasons, DayNum=np.tile(np.linspace(70, 132, n).astype(int), 5), A=np.arange(len(seasons)),
                        B=np.arange(len(seasons)) + 1000, home=rng.integers(-1, 2, len(seasons)),
                        y=(table.POM + rng.normal(size=len(seasons)) > 0).astype(int))


def test_walk_forward_never_trains_on_the_forecast_season_or_later() -> None:
    table = model_table(np.random.default_rng(1))
    first, _ = walk_forward(table)
    assert sorted(first.Season.unique()) == [2016, 2017]
    flipped, _ = walk_forward(table.assign(y=table.y.where(table.Season.lt(2016), 1 - table.y)))
    in_2016, in_2017 = first.Season.eq(2016), first.Season.eq(2017)
    pd.testing.assert_series_equal(first.p_model[in_2016], flipped.p_model[in_2016])
    assert (first.p_model[in_2017] - flipped.p_model[in_2017]).abs().max() > 0.01  # 2016 does train 2017


def test_c_uses_earlier_seasons_and_the_2015_split_only_for_2016() -> None:
    losses = pd.DataFrame([[1.0, 2.0, 3.0], [3.0, 1.0, 2.0], [9.0, 9.0, 0.0]], index=[2015, 2016, 2017], columns=C_GRID)
    assert [best_c(losses, season) for season in (2016, 2017)] == [0.01, 0.1]


def test_swapping_the_teams_gives_one_minus_the_probability() -> None:
    rng = np.random.default_rng(2)
    columns = [*SYSTEMS, RATING, "home"]
    rows = pd.DataFrame(rng.normal(size=(20, len(columns))), columns=columns)
    weights = np.array(list(json.loads((ROOT / "models/game_model_2027.json").read_text())["coefficients"].values()))
    np.testing.assert_allclose(win_probability(-rows, columns, weights), 1 - win_probability(rows, columns, weights), atol=1e-12)


def test_paired_season_test_matches_a_hand_worked_example() -> None:
    # Differences -1, -2 and -3: mean -2, standard deviation 1, and t(0.975, 2 df) = 4.302653.
    # Two of the 8 sign patterns give a mean at least 2 away from 0.
    result = paired_season_test(pd.Series([1.0, 1.0, 1.0]), pd.Series([2.0, 3.0, 4.0]))
    half = 4.302653 / np.sqrt(3)
    assert result["difference"] == pytest.approx(-2)
    assert (result["ci_low"], result["ci_high"]) == pytest.approx((-2 - half, -2 + half), abs=1e-6)
    assert result["sign_flip_p"] == 0.25 and result["seasons_ahead"] == 3


def trank_row(first: str, second: str, line: str, points: tuple, scores: tuple, neutral: bool = False) -> list:
    """One row laid out like a T-Rank season file."""
    row = [""] * 55
    row[1], row[7], row[8], row[14], row[27], row[28] = "1/20/16", "1" if neutral else "0", first, second, *scores
    row[54] = str(["key", "1/20/16", line, *points, *scores])
    return row


def test_trank_probabilities_belong_to_the_right_team(tmp_path) -> None:
    path = tmp_path / "2016_super_sked.csv"
    with path.open("w", newline="", encoding="utf-8") as handle:
        csv.writer(handle).writerows([
            trank_row("Duke", "Kansas", "Kansas -5.0, 75-70 (68%)", (70.0, 75.0), (80, 60)),  # home team favored
            trank_row("Iowa", "Duke", "Duke -9.7, 77-68 (79%)", (68.0, 77.0), (61, 70)),  # favorite is the lower ID
            trank_row("Kansas", "Iowa", "Kansas -1.0, 70-69 (55%)", (70.0, 69.0), (65, 66), neutral=True),
            trank_row("Queens", "Kansas", "Kansas -9.7, 77-68 (79%)", (68.0, 77.0), (61, 70)),
            trank_row("Duke", "Tiny College", "Duke (100%)", (108.0, 31.0), (99, 40)),  # no line and no Kaggle team
        ])
    lines = read_pregame_lines(path, 2016, datetime(2015, 11, 2), TEAMS.get)
    assert lines.DayNum.eq(79).all()
    assert list(zip(lines.A, lines.B)) == [(1, 2), (1, 3), (2, 3), (2, 4)]
    assert lines.p_trank.tolist() == pytest.approx([0.32, 0.79, 0.55, 0.79])
    assert lines.trank_home.tolist() == [-1, 1, 0, 1]

    games = lines[["Season", "DayNum", "A", "B"]].assign(score_A=[80, 70, 65, 70], score_B=[60, 61, 67, 61])
    forecasts = games[["Season", "DayNum", "A", "B"]].assign(y=[1, 1, 0, 1], home=[-1, 0, 0, 1], p_model=0.5)
    matched = match_games(forecasts, lines, games)
    assert matched.status.tolist() == ["compared", "venue differs", "final score differs", "school name added later"]


def test_committed_2027_weights_hold_the_whole_model() -> None:
    model = json.loads((ROOT / "models/game_model_2027.json").read_text(encoding="utf-8"))
    assert model["ranking_systems"] == list(SYSTEMS) and len(SYSTEMS) == 15
    assert list(model["coefficients"]) == [*SYSTEMS, "efficiency_rating", "home"]
    assert (model["C"], model["rating_half_life_days"], model["rating_penalty"]) == (0.1, 60, 5.0)
    assert max(model["training_seasons"]) < model["season"] == 2027 and 2020 not in model["training_seasons"]
