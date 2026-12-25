"""The front-page charts and claims can be recomputed from files in the repository."""

from __future__ import annotations

from pathlib import Path

import pandas as pd
import pytest

from scripts.draw_result_charts import BRACKET_RESULT, bracket_differences
from scripts.topics.team_traits_vs_finish import trait_table

ROOT = Path(__file__).resolve().parents[1]


def test_trait_table_matches_the_committed_file() -> None:
    teams = pd.read_csv(ROOT / "data/processed/cbb_training_clean.csv")
    teams = teams[teams["round"].notna()].assign(finish_depth=lambda d: d["round"] + 1)
    saved = pd.read_csv(ROOT / "reports/robustness/team_traits_vs_finish.csv")
    pd.testing.assert_frame_equal(trait_table(teams), saved, atol=1e-6, rtol=0)
    assert set(saved.loc[saved["same_seed_p_corrected"] < 0.05, "statistic"]) == {
        "Overall rating (Barthag)", "Offensive efficiency"}


def test_bracket_chart_matches_the_report() -> None:
    differences = bracket_differences().set_index("season")["difference"]
    assert list(differences.index) == [2021, 2022, 2023, 2024, 2025, 2026]
    assert (differences < 0).sum() == 4
    assert BRACKET_RESULT[0] == pytest.approx(differences.mean(), abs=5e-5)
    report = (ROOT / "reports/model_vs_seeds_powered.md").read_text(encoding="utf-8")
    assert "-0.0059 [-0.0123, +0.0004]" in report
