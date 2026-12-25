#!/usr/bin/env python3
"""Draw the two result charts on the front page from the saved scores. Nothing is scored again.

Reads reports/game_model/ and data/processed/powered_game_predictions_2010_2026.csv.
Writes reports/figures/game_model_vs_trank.png and reports/figures/bracket_model_vs_seeds.png.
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

FIGURES = REPO_ROOT / "reports/figures"
BRACKET_RESULT = (-0.0059, -0.0123, 0.0004)  # reports/model_vs_seeds_powered.md, paired tests


def draw_game_model() -> None:
    folder = REPO_ROOT / "reports/game_model"
    seasons = pd.read_csv(folder / "season_comparison.csv").rename(columns={
        "log_loss_difference": "difference", "log_loss_ci_low": "low", "log_loss_ci_high": "high"})
    overall = json.loads((folder / "summary.json").read_text(encoding="utf-8"))["seasons_2016_to_2026"]["log_loss"]
    save_season_comparison(
        seasons, (overall["difference"], overall["ci_low"], overall["ci_high"]), FIGURES / "game_model_vs_trank.png",
        title="Game model against T-Rank: log loss by season",
        subtitle="Game model minus T-Rank, per late-season game. Bars are 95% intervals. 2020 is left out.",
        average_label="All seasons", above="T-Rank better", below="Game model better",
    )


def bracket_differences() -> pd.DataFrame:
    """Brier score of the frozen model minus that of seed-pair win rates, for each scored tournament."""
    games = pd.read_csv(REPO_ROOT / "data/processed/powered_game_predictions_2010_2026.csv")
    games = games[games["year"] >= 2021]
    loss = (games["p_frozen"] - games["a_won"]) ** 2 - (games["p_seed"] - games["a_won"]) ** 2
    if round(loss.mean(), 4) != BRACKET_RESULT[0]:
        raise ValueError("The saved predictions do not match the reported Brier difference")
    return loss.groupby(games["year"]).mean().rename("difference").rename_axis("season").reset_index()


def draw_bracket_model() -> None:
    save_season_comparison(
        bracket_differences(), BRACKET_RESULT, FIGURES / "bracket_model_vs_seeds.png",
        title="Bracket model against seed win rates: Brier score by tournament",
        subtitle="Bracket model minus seed-pair win rates, per game. The bar is the 95% interval for all six tournaments.",
        average_label="All six", above="Seed win rates better", below="Bracket model better",
    )


def main() -> int:
    argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter).parse_args()
    draw_game_model()
    draw_bracket_model()
    print(f"Charts written to {FIGURES}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
