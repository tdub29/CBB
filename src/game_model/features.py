"""One row per late-season game, holding only what was known before tipoff."""

from __future__ import annotations

import numpy as np
import pandas as pd
from scipy.special import ndtri

from .data import KEYS
from .ratings import RATING_GRID, RatingSettings, season_ratings

FIRST_DAY, LAST_DAY = 70, 132  # Kaggle DayNum: about mid-January to Selection Sunday
MAX_RANKING_AGE = 14  # days
SYSTEMS = ("BWE", "COL", "DCI", "DII", "DOK", "DOL", "KPK", "LOG", "MAS", "MOR", "PGH", "POM", "TRK", "TRP", "WIL")


def ranking_strength(rankings: pd.DataFrame) -> pd.DataFrame:
    """Turn each rank into a normal score: 0 for the middle team, about +2.8 for the best and -2.8 for the worst."""
    teams = rankings.groupby(["Season", "SystemName", "RankingDayNum"]).TeamID.transform("count")
    share_below = ((teams - rankings.OrdinalRank + 0.5) / teams).clip(0.0025, 0.9975)
    return rankings.assign(strength=ndtri(share_below))


def latest_strength(games: pd.DataFrame, strength: pd.DataFrame, side: str) -> pd.Series:
    """One system's newest score for team A or B on game day, missing if it is over MAX_RANKING_AGE days old.

    Kaggle dates a ranking by the first day it may be used to forecast, so a ranking dated on game day holds
    results through the day before.
    """
    left = games[["Season", "DayNum", side]].rename(columns={side: "TeamID"}).rename_axis("game").reset_index()
    right = strength[["Season", "TeamID", "RankingDayNum", "strength"]].sort_values("RankingDayNum")
    found = pd.merge_asof(left.sort_values("DayNum"), right, left_on="DayNum", right_on="RankingDayNum",
                          by=["Season", "TeamID"], tolerance=MAX_RANKING_AGE)
    return found.set_index("game").strength.reindex(games.index)


def add_rating_differences(rows: pd.DataFrame, games: pd.DataFrame, grid: tuple[RatingSettings, ...]) -> pd.DataFrame:
    """Add A minus B in each rating, in units of 10 points per 100 possessions."""
    ratings = pd.concat([
        season_ratings(games[games.Season.eq(season)], np.sort(late.DayNum.unique()), grid).assign(Season=season)
        for season, late in rows.groupby("Season")
    ]).set_index(["Season", "DayNum", "TeamID"])
    a, b = (ratings.loc[pd.MultiIndex.from_frame(rows[["Season", "DayNum", side]])].to_numpy() for side in "AB")
    return rows.assign(**dict(zip(ratings.columns, (a - b).T / 10)))


def build_features(games: pd.DataFrame, rankings: pd.DataFrame, grid: tuple[RatingSettings, ...] = RATING_GRID) -> pd.DataFrame:
    """Every late-season game with its ranking and rating differences, A minus B; a ranking may be missing."""
    rows = games.loc[games.DayNum.between(FIRST_DAY, LAST_DAY), [*KEYS, "y", "home"]].reset_index(drop=True)
    strength = ranking_strength(rankings)
    for system in SYSTEMS:
        own = strength[strength.SystemName.eq(system)]
        rows[system] = latest_strength(rows, own, "A") - latest_strength(rows, own, "B")
    return add_rating_differences(rows, games, grid)
