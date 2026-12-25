"""Team ratings from scoring margin per 100 possessions, adjusted for opponent and home court."""

from __future__ import annotations

from typing import NamedTuple

import numpy as np
import pandas as pd
from scipy import sparse
from scipy.linalg import solve


class RatingSettings(NamedTuple):
    """Days until a game counts half (None: games never fade) and the ridge penalty on team ratings."""

    half_life: int | None
    penalty: float

    @property
    def column(self) -> str:
        """Name of the rating with these settings."""
        return f"rating_half_life_{self.half_life or 'none'}_penalty_{self.penalty:g}"


# The first of two equally good settings is chosen.
RATING_GRID = tuple(RatingSettings(h, p) for h in (None, 60, 30) for p in (10.0, 5.0, 20.0))


def season_ratings(games: pd.DataFrame, days: np.ndarray, grid: tuple[RatingSettings, ...] = RATING_GRID) -> pd.DataFrame:
    """One season's ratings on the morning of each day, from the games played before that day.

    A game's margin is modeled as the rating of A minus the rating of B plus home court. Team ratings are
    shrunk toward 0; home court is not.
    """
    teams = np.union1d(games.A, games.B)
    n, row, one = len(teams), np.arange(len(games)), np.ones(len(games))
    columns = np.r_[np.searchsorted(teams, games.A), np.searchsorted(teams, games.B), np.full(len(games), n)]
    design = sparse.csr_matrix((np.r_[one, -one, games.home], (np.r_[row, row, row], columns)), shape=(len(games), n + 1))
    margin, played = games.margin.to_numpy(), games.DayNum.to_numpy()
    shrink = np.diag(np.r_[np.ones(n), 0.0])
    tables = []
    for day in days:
        past = played < day
        x, y, age = design[past], margin[past], day - played[past]
        ratings = {"DayNum": day, "TeamID": teams}
        for half_life in dict.fromkeys(s.half_life for s in grid):
            weight = np.ones(len(y)) if half_life is None else 0.5 ** (age / half_life)
            weighted = (sparse.diags(weight) @ x).T
            normal, target = (weighted @ x).toarray(), weighted @ y
            for settings in grid:
                if settings.half_life == half_life:
                    ratings[settings.column] = solve(normal + settings.penalty * shrink, target, assume_a="pos")[:n]
        tables.append(pd.DataFrame(ratings))
    return pd.concat(tables, ignore_index=True)
