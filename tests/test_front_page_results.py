"""The numbers on the front page match the saved results, and the trait table can be rebuilt."""

from __future__ import annotations

import json
from pathlib import Path

import pandas as pd

from scripts.topics.team_traits_vs_finish import trait_table

ROOT = Path(__file__).resolve().parents[1]


def test_front_page_quotes_the_saved_game_model_scores() -> None:
    page = " ".join((ROOT / "README.md").read_text(encoding="utf-8").split())
    saved = json.loads((ROOT / "reports/game_model/summary.json").read_text(encoding="utf-8"))
    nine, ten = saved["seasons_2016_to_2025"], saved["seasons_2016_to_2026"]
    loss = nine["log_loss"]
    assert loss["seasons_ahead"] == loss["seasons"] == 9
    assert f"{nine['games']:,} games in nine seasons" in page
    assert f"{ten['log_loss']['difference']:.4f} over ten seasons" in page
    assert f"{loss['model']:.4f} against {loss['trank']:.4f}" in page
    assert f"{loss['difference']:.4f} per game" in page
    assert f"{loss['ci_low']:.4f} to {loss['ci_high']:.4f}" in page


def test_trait_table_matches_the_committed_file() -> None:
    teams = pd.read_csv(ROOT / "data/processed/cbb_training_clean.csv")
    teams = teams[teams["round"].notna()].assign(finish_depth=lambda d: d["round"] + 1)
    saved = pd.read_csv(ROOT / "reports/robustness/team_traits_vs_finish.csv")
    pd.testing.assert_frame_equal(trait_table(teams), saved, atol=1e-6, rtol=0)
    assert set(saved.loc[saved["same_seed_p_corrected"] < 0.05, "statistic"]) == {
        "Overall rating (Barthag)", "Offensive efficiency"}
