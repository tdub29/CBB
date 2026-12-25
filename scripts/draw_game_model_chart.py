#!/usr/bin/env python3
"""Draw the front-page chart of the game model against T-Rank from the saved scores. Nothing is scored again.

Reads reports/game_model/ and writes reports/figures/game_model_vs_trank.png.
"""

from __future__ import annotations

import argparse
import json
import sys
from pathlib import Path

import pandas as pd

REPO_ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(REPO_ROOT))

from src.visualization.season_comparison import save_season_comparison

SCORES = REPO_ROOT / "reports/game_model"
FIGURE = REPO_ROOT / "reports/figures/game_model_vs_trank.png"


def main() -> int:
    argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter).parse_args()
    overall = json.loads((SCORES / "summary.json").read_text(encoding="utf-8"))["seasons_2016_to_2025"]["log_loss"]
    average = (overall["difference"], overall["ci_low"], overall["ci_high"])
    save_season_comparison(pd.read_csv(SCORES / "season_comparison.csv"), average, (2016, 2025), FIGURE)
    print(f"Chart written to {FIGURE}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
