"""Fit the model and forecast each season from earlier seasons only.

The model is a logistic regression without an intercept on differences between two teams: 15 published
rankings, one efficiency rating and home court. Swapping the teams flips the sign of every feature, so the two
win probabilities always add to 1.
"""

from __future__ import annotations

import numpy as np
import pandas as pd
from scipy.special import expit
from sklearn.linear_model import LogisticRegression

from .data import KEYS, MODEL_START
from .evaluation import log_loss
from .features import SYSTEMS
from .ratings import RATING_GRID

C_GRID = (0.01, 0.1, 1.0)  # inverse L2 penalty; the first of two equally good values is chosen
SPLIT_DAY = 101  # C for the first forecast season: fit 2015 through this day, validate on the rest of 2015


def fit_weights(rows: pd.DataFrame, columns: list[str], c: float) -> np.ndarray:
    """Logistic regression weights, one per column."""
    model = LogisticRegression(C=c, fit_intercept=False, solver="newton-cholesky", tol=1e-10, max_iter=1000)
    return model.fit(rows[columns].to_numpy(), rows.y.to_numpy()).coef_[0]


def win_probability(rows: pd.DataFrame, columns: list[str], weights: np.ndarray) -> pd.Series:
    """Chance that team A wins."""
    return pd.Series(expit(rows[columns].to_numpy() @ weights), index=rows.index)


def forecast_forward(rows: pd.DataFrame, columns: list[str], c: float) -> pd.Series:
    """Forecast every season but the first, each with weights fitted on the seasons before it."""
    forecasts = []
    for season in sorted(rows.Season.unique())[1:]:
        weights = fit_weights(rows[rows.Season.lt(season)], columns, c)
        forecasts.append(win_probability(rows[rows.Season.eq(season)], columns, weights))
    return pd.concat(forecasts)


def season_log_loss(rows: pd.DataFrame, p: pd.Series) -> pd.Series:
    """Mean log loss of each forecast season."""
    return log_loss(rows.y[p.index], p).groupby(rows.Season[p.index]).mean()


def validate_ratings(features: pd.DataFrame) -> pd.DataFrame:
    """Log loss by season for each rating, in a small model with KenPom's ranking, the rating and home court."""
    rows = features.dropna(subset=["POM"])
    return pd.DataFrame({s.column: season_log_loss(rows, forecast_forward(rows, ["POM", s.column, "home"], 1.0))
                         for s in RATING_GRID})


def model_rows(features: pd.DataFrame) -> pd.DataFrame:
    """Games from 2015 on in which all 15 systems rank both teams."""
    return features[features.Season.ge(MODEL_START)].dropna(subset=list(SYSTEMS))


def validate_c(rows: pd.DataFrame, columns: list[str]) -> tuple[pd.DataFrame, pd.DataFrame]:
    """Forecasts of every season but the first at each C, and the log loss by season.

    The first season has no earlier one, so its row of losses comes from the split inside it.
    """
    forecasts = pd.DataFrame({c: forecast_forward(rows, columns, c) for c in C_GRID})
    losses = pd.DataFrame({c: season_log_loss(rows, forecasts[c]) for c in C_GRID})
    first = rows[rows.Season.eq(rows.Season.min())]
    early, late = first[first.DayNum.le(SPLIT_DAY)], first[first.DayNum.gt(SPLIT_DAY)]
    split = [log_loss(late.y, win_probability(late, columns, fit_weights(early, columns, c))).mean() for c in C_GRID]
    losses.loc[first.Season.iloc[0]] = split
    return forecasts, losses.sort_index()


def best_rating(losses: pd.DataFrame, season: int) -> str:
    """Rating with the lowest mean loss over earlier seasons."""
    return losses[losses.index < season].mean().idxmin()


def best_c(losses: pd.DataFrame, season: int) -> float:
    """C with the lowest mean loss over earlier forecast seasons; the split counts only when there are none."""
    earlier = losses[losses.index < season]
    return float((earlier.iloc[1:] if len(earlier) > 1 else earlier).mean().idxmin())


def walk_forward(features: pd.DataFrame) -> tuple[pd.DataFrame, pd.DataFrame]:
    """Forecasts of every season after 2015, and the settings chosen for each from the seasons before it."""
    rating_losses, rows = validate_ratings(features), model_rows(features)
    validated, forecasts, settings = {}, [], []
    for season in sorted(rows.Season.unique())[1:]:
        rating = best_rating(rating_losses, season)
        if rating not in validated:
            validated[rating] = validate_c(rows, [*SYSTEMS, rating, "home"])
        by_c, c_losses = validated[rating]
        c = best_c(c_losses, season)
        games = rows[rows.Season.eq(season)]
        forecasts.append(games[[*KEYS, "y", "home"]].assign(p_model=by_c.loc[games.index, c]))
        settings.append({"season": int(season), "games": len(games), "rating": rating, "C": c})
    return pd.concat(forecasts, ignore_index=True), pd.DataFrame(settings)


def fit_season(features: pd.DataFrame, season: int) -> dict:
    """The model for one season: settings and weights from every earlier season."""
    features = features[features.Season.lt(season)]
    rows, rating = model_rows(features), best_rating(validate_ratings(features), season)
    columns = [*SYSTEMS, rating, "home"]
    c = best_c(validate_c(rows, columns)[1], season)
    settings = next(s for s in RATING_GRID if s.column == rating)
    return {
        "season": season,
        "ranking_systems": list(SYSTEMS),
        "coefficients": dict(zip([*SYSTEMS, "efficiency_rating", "home"], fit_weights(rows, columns, c).tolist())),
        "C": c,
        "rating_half_life_days": settings.half_life,
        "rating_penalty": settings.penalty,
        "training_seasons": [int(s) for s in sorted(rows.Season.unique())],
        "training_games": len(rows),
        "first_day": int(rows.DayNum.min()),
        "last_day": int(rows.DayNum.max()),
    }
