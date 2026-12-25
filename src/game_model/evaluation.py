"""Score forecasts and compare the model with T-Rank season by season."""

from __future__ import annotations

from itertools import product

import numpy as np
import pandas as pd
from scipy.stats import t as student_t

from .features import FIRST_DAY


def log_loss(y: pd.Series, p: pd.Series) -> pd.Series:
    """Log loss of each game."""
    p = p.clip(1e-6, 1 - 1e-6)
    return -(y * np.log(p) + (1 - y) * np.log(1 - p))


def brier(y: pd.Series, p: pd.Series) -> pd.Series:
    """Squared error of each game."""
    return (p - y) ** 2


METRICS = {"log_loss": log_loss, "brier": brier}


def paired_season_test(model: pd.Series, trank: pd.Series) -> dict:
    """Mean of the season differences, its 95% t interval and an exact two-sided sign-flip p value.

    Each season counts once, because games within a season are not independent.
    """
    d = model.to_numpy() - trank.to_numpy()
    half = student_t.ppf(0.975, len(d) - 1) * d.std(ddof=1) / np.sqrt(len(d))
    flipped = np.array(list(product((1, -1), repeat=len(d)))) @ d / len(d)
    return {
        "model": float(model.mean()),
        "trank": float(trank.mean()),
        "difference": float(d.mean()),
        "ci_low": float(d.mean() - half),
        "ci_high": float(d.mean() + half),
        "sign_flip_p": float(np.mean(np.abs(flipped) >= abs(d.mean()) - 1e-15)),
        "seasons": len(d),
        "seasons_ahead": int((d < 0).sum()),
    }


def one_season_half_width(d: pd.Series, games: pd.DataFrame) -> float:
    """Half-width of a 95% interval for one season's mean difference.

    Games on the same day, in the same week or with a team in common may be correlated, so the widest of the
    three clustered intervals is used.
    """
    error = d - d.mean()
    by_day = error.groupby(games.DayNum).sum()
    by_week = error.groupby((games.DayNum - FIRST_DAY) // 7).sum()
    by_team = pd.concat([error, error]).groupby(np.r_[games.A, games.B]).sum()
    by_pair = error.groupby([games.A, games.B]).sum()  # counted under both teams, so taken off once
    clusters = ((len(by_day), (by_day**2).sum()), (len(by_week), (by_week**2).sum()),
                (len(by_team), (by_team**2).sum() - (by_pair**2).sum()))
    return max(student_t.ppf(0.975, k - 1) * np.sqrt(k / (k - 1) * squares) / len(d) for k, squares in clusters)


def season_comparison(games: pd.DataFrame, trank: str = "p_trank") -> pd.DataFrame:
    """Mean loss of the model and of T-Rank in each season, and the difference with that season's own interval."""
    rows = []
    for season, x in games.groupby("Season"):
        row = {"season": int(season), "games": len(x)}
        for metric, loss in METRICS.items():
            model_loss, trank_loss = loss(x.y, x.p_model), loss(x.y, x[trank])
            d = model_loss - trank_loss
            half = one_season_half_width(d, x)
            row |= {f"model_{metric}": model_loss.mean(), f"trank_{metric}": trank_loss.mean(),
                    f"{metric}_difference": d.mean(), f"{metric}_ci_low": d.mean() - half, f"{metric}_ci_high": d.mean() + half}
        rows.append(row)
    return pd.DataFrame(rows)


def pooled_comparison(matched: pd.DataFrame, statuses: tuple[str, ...] = ("compared",), trank: str = "p_trank") -> dict:
    """The season-level test on the games with one of the given statuses, and why the other games are left out."""
    used = matched.status.isin(statuses)
    games = matched[used]
    by_season = season_comparison(games, trank)
    return {
        "games": len(games),
        "forecasts": len(matched),
        "coverage": len(games) / len(matched),
        "games_left_out": {reason: int(n) for reason, n in matched.status[~used].value_counts().items()},
        "mean_absolute_probability_gap": float((games.p_model - games[trank]).abs().mean()),
        **{m: paired_season_test(by_season[f"model_{m}"], by_season[f"trank_{m}"]) for m in METRICS},
    }
