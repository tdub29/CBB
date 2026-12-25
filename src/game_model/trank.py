"""Read the pregame percentages saved in Bart Torvik's T-Rank season files and match them to the model's games."""

from __future__ import annotations

import ast
import csv
import re
import unicodedata
from collections.abc import Callable
from datetime import datetime
from pathlib import Path

import numpy as np
import pandas as pd

from .data import KEYS, ROOT, input_file, kaggle_csv

TRANK_DIR = ROOT / "data/external/trank_pregame"
TRANK_2026_FILE = ROOT / "data/raw/torvik_2026/2026_super_sked.csv"
# Saved before the game, e.g. "Iowa St. -9.7, 77-68 (79%)".
PREGAME_LINE = re.compile(r"^(?P<favorite>.+) -\d+(?:\.\d+)?, \d+-\d+ \((?P<percent>\d+)%\)$")

RENAMED = {  # T-Rank's name and Kaggle's, for the seven schools no Kaggle spelling covers
    "Cal St. Bakersfield": "CS Bakersfield",
    "Mississippi Valley St.": "MS Valley St",
    "Queens": "Queens NC",
    "Saint Francis": "St Francis PA",
    "Southeast Missouri St.": "SE Missouri St",
    "Texas A&M Corpus Chris": "TAM C. Christi",
    "UT Rio Grande Valley": "UTRGV",
}
# The main comparison was fixed before these names were added, so it leaves the seven schools out except in the
# seasons when their NCAA tournament seed had already confirmed the match. A sensitivity check adds the rest.
CONFIRMED_BY_SEED = {("Cal St. Bakersfield", 2016), ("Texas A&M Corpus Chris", 2023), ("Queens", 2026)}


def simplify(name: str) -> str:
    """Lower-case letters and digits only, without accents."""
    return re.sub(r"[^a-z0-9]", "", unicodedata.normalize("NFKD", name).encode("ascii", "ignore").decode().lower())


def team_lookup(kaggle_dir: Path) -> Callable[[str], int | None]:
    """A function from T-Rank's team name to Kaggle's TeamID, or None if no single team fits."""
    teams, spellings = kaggle_csv(kaggle_dir, "MTeams.csv"), kaggle_csv(kaggle_dir, "MTeamSpellings.csv")
    ids: dict[str, set[int]] = {}
    for name, team in [*zip(teams.TeamName, teams.TeamID), *zip(spellings.TeamNameSpelling, spellings.TeamID)]:
        ids.setdefault(simplify(str(name)), set()).add(int(team))

    def lookup(name: str) -> int | None:
        found = ids.get(simplify(RENAMED.get(name, name)), set())
        return min(found) if len(found) == 1 else None

    return lookup


def unrounded(points: tuple[float, float], percent: int) -> float:
    """The favorite's chance from the saved projected points, or the saved percentage if the two disagree."""
    p = 1 / (1 + (min(points) / max(points)) ** 11.5)
    return p if int(100 * p + 0.5) == percent else percent / 100


def read_pregame_lines(path: Path, season: int, day_zero: datetime, lookup: Callable[[str], int | None]) -> pd.DataFrame:
    """T-Rank's saved pregame chance for every game between two known teams, seen from the lower TeamID.

    The file has no header. The last field holds the line as it stood before the game; the line near the front
    of each row is recomputed later and is not used. The second team listed is at home unless field 7 is 1.
    """
    games = []
    with path.open(encoding="utf-8", newline="") as handle:
        for row in csv.reader(handle):
            if not row[54]:
                continue
            saved, names = ast.literal_eval(row[54]), (row[8], row[14])
            line, first, second = PREGAME_LINE.match(saved[2]), lookup(names[0]), lookup(names[1])
            if line is None or first is None or second is None:
                continue
            if names.count(line["favorite"]) != 1:
                raise ValueError(f"{path.name}: the favorite is not exactly one of the two teams in {saved[2]!r}")
            a, b = (0, 1) if first < second else (1, 0)
            percent = int(line["percent"])
            chances = percent / 100, unrounded((float(saved[3]), float(saved[4])), percent)
            if line["favorite"] != names[a]:
                chances = tuple(1 - p for p in chances)
            games.append({
                "Season": season,
                "DayNum": (datetime.strptime(row[1], "%m/%d/%y") - day_zero).days,
                "A": min(first, second),
                "B": max(first, second),
                "p_trank": chances[0],
                "p_trank_unrounded": chances[1],
                "trank_home": 0 if row[7] == "1" else 1 if a == 1 else -1,
                "trank_score_A": float(row[27 + a] or "nan"),
                "trank_score_B": float(row[27 + b] or "nan"),
                "renamed": any(name in RENAMED and (name, season) not in CONFIRMED_BY_SEED for name in names),
            })
    lines = pd.DataFrame(games).drop_duplicates(KEYS, keep=False)
    chance = ["p_trank", "p_trank_unrounded"]
    return lines.assign(**lines[chance].clip(0.005, 0.995))  # a saved 100% is read as 99.5%


def load_pregame_lines(trank_dir: Path, kaggle_dir: Path, seasons: list[int]) -> pd.DataFrame:
    """Saved pregame lines of several seasons; the 2026 file is already in this repository."""
    lookup, day_zero = team_lookup(kaggle_dir), kaggle_csv(kaggle_dir, "MSeasons.csv").set_index("Season").DayZero
    tables = []
    for season in seasons:
        name = f"{season}_super_sked.csv"
        in_repo = season == 2026 and not (trank_dir / name).is_file()
        path = TRANK_2026_FILE if in_repo else input_file(trank_dir, name, TRANK_DIR / "README.md")
        tables.append(read_pregame_lines(path, season, datetime.strptime(day_zero[season], "%m/%d/%Y"), lookup))
    return pd.concat(tables, ignore_index=True)


def match_games(forecasts: pd.DataFrame, lines: pd.DataFrame, games: pd.DataFrame) -> pd.DataFrame:
    """Every forecast with T-Rank's line for the same teams and date, and a status that says if it is compared."""
    x = forecasts.merge(games[[*KEYS, "score_A", "score_B"]], on=KEYS, validate="one_to_one")
    x = x.merge(lines, on=KEYS, how="left", validate="one_to_one")
    reasons = {
        "no T-Rank line on that date": x.p_trank.isna(),
        "final score differs": x.score_A.ne(x.trank_score_A) | x.score_B.ne(x.trank_score_B),
        "venue differs": x.home.ne(x.trank_home),
        "school name added later": x.renamed.eq(True),
    }
    return x.assign(status=np.select(list(reasons.values()), list(reasons), default="compared"))
