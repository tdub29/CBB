"""Load the Kaggle results and rankings that the game model is built from."""

from __future__ import annotations

from pathlib import Path

import pandas as pd

ROOT = Path(__file__).resolve().parents[2]
KAGGLE_DIR = ROOT / "data/external/kaggle"
RESULTS_FILE = "MRegularSeasonDetailedResults.csv"
RANKINGS_FILE = "MMasseyOrdinals.csv"
KEYS = ["Season", "DayNum", "A", "B"]

BOX_SCORE_START = 2003  # first season with box scores
MODEL_START = 2015  # first season of the model's training games
LAST_SEASON = 2026
CANCELLED_SEASON = 2020  # no NCAA tournament was played


class MissingInput(FileNotFoundError):
    """A file the reader has to download or create first is not there."""


def input_file(folder: Path, name: str, readme: Path) -> Path:
    """Path of a downloaded input, or an error that says where to get it."""
    path = folder / name
    if not path.is_file():
        raise MissingInput(f"{path} is missing; {readme.relative_to(ROOT).as_posix()} says how to get it.")
    return path


def kaggle_csv(folder: Path, name: str) -> pd.DataFrame:
    """Read one Kaggle file."""
    return pd.read_csv(input_file(folder, name, KAGGLE_DIR / "README.md"))


def in_scope(season: pd.Series) -> pd.Series:
    """Seasons the model uses."""
    return season.between(BOX_SCORE_START, LAST_SEASON) & season.ne(CANCELLED_SEASON)


def load_games(folder: Path) -> pd.DataFrame:
    """Regular-season games seen from team A, the lower TeamID.

    `y` is 1 if A won, `home` is +1, 0 or -1 for A at home, neutral or away, and `margin` is A's scoring
    margin per 100 possessions.
    """
    raw = kaggle_csv(folder, RESULTS_FILE)
    raw = raw[in_scope(raw.Season)].reset_index(drop=True)
    a_won = raw.WTeamID < raw.LTeamID
    winner_home = raw.WLoc.map({"H": 1, "N": 0, "A": -1})
    possessions = sum(raw[f"{s}FGA"] - raw[f"{s}OR"] + raw[f"{s}TO"] + 0.475 * raw[f"{s}FTA"] for s in "WL") / 2
    if winner_home.isna().any() or not possessions.gt(0).all():
        raise ValueError(f"{RESULTS_FILE} has a game with an unknown venue or no possessions")
    games = pd.DataFrame({
        "Season": raw.Season,
        "DayNum": raw.DayNum,
        "A": raw.WTeamID.where(a_won, raw.LTeamID),
        "B": raw.LTeamID.where(a_won, raw.WTeamID),
        "y": a_won.astype(int),
        "home": winner_home.where(a_won, -winner_home),
        "score_A": raw.WScore.where(a_won, raw.LScore),
        "score_B": raw.LScore.where(a_won, raw.WScore),
    })
    return games.assign(margin=100 * (games.score_A - games.score_B) / possessions)


def load_rankings(folder: Path, systems: tuple[str, ...]) -> pd.DataFrame:
    """Published rankings of the chosen systems, one row per system, day and team."""
    ranks = kaggle_csv(folder, RANKINGS_FILE)
    return ranks[ranks.SystemName.isin(systems) & in_scope(ranks.Season)].reset_index(drop=True)
