#!/usr/bin/env python3
"""Rank correlation of 12 team statistics with NCAA tournament finish, before and after accounting for seed.

Each value is the average of the yearly correlations, with a 95% t interval across tournaments. "Same seed" compares
each team with the average for its seed line. P values are corrected for all 108 tests run (27 statistics, through
2025 and through 2026, with and without seed), not only the 12 shown here.

Writes reports/robustness/team_traits_vs_finish.csv and reports/figures/team_traits_vs_finish.png.
"""

from __future__ import annotations

import argparse
import sys
from pathlib import Path

import matplotlib.pyplot as plt
import numpy as np
import pandas as pd
from scipy.stats import t

REPO_ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO_ROOT))

from scripts.topics.series_metric_inference import interval, rho
from src.frozen_inputs import write_csv
from src.visualization.palette import PROJECT_PALETTE, apply_report_background, set_project_theme

TRAITS = [  # label, column in cbb_training_clean.csv, first year with full data, +1 or -1 so that higher is better
    ("Overall rating (Barthag)", "Barthag", 2008, 1),
    ("Offensive efficiency", "AdjOE", 2008, 1),
    ("Defensive efficiency", "AdjDE", 2008, -1),
    ("Schedule strength", "ELITESOS", 2008, 1),
    ("Coach's March games, 2013 on", "coach_tourn_games_5y", 2013, 1),
    ("Size (effective height)", "EFFHGT", 2008, 1),
    ("Ball security", "TOR", 2008, -1),
    ("Three-point percentage", "3P%", 2008, 1),
    ("Defensive rebounding", "DRB", 2008, -1),  # the column is the opponents' offensive rebounding rate
    ("Tempo", "Adj T.", 2008, 1),
    ("Free throw rate", "FTR", 2008, 1),
    ("Player experience", "EXP.", 2008, 1),
]
TESTS_RUN = 108


def trait_table(teams: pd.DataFrame) -> pd.DataFrame:
    """One row per statistic. ``teams`` has one row per tournament team, with ``finish_depth`` from 1 to 7."""
    rows = []
    for label, column, first_year, sign in TRAITS:
        data = teams.loc[teams["year"] >= first_year, ["year", "seed", "finish_depth"]].assign(x=sign * teams[column])
        if data.isna().any().any():
            raise ValueError(f"{column} has missing values")
        yearly = {mode: np.array([rho(group, mode) for _, group in data.groupby("year")]) for mode in ("raw", "within_seed")}
        same_seed = yearly["within_seed"]
        n, mean = len(same_seed), same_seed.mean()
        se = same_seed.std(ddof=1) / np.sqrt(n)
        low, high = interval(mean, se, n, 0.05)
        p = 2 * t.sf(abs(mean / se), n - 1)
        rows.append({
            "statistic": label, "teams": len(data), "tournaments": n, "all_teams_rho": yearly["raw"].mean(),
            "same_seed_rho": mean, "same_seed_ci_low": low, "same_seed_ci_high": high,
            "same_seed_p": p, "same_seed_p_corrected": min(1.0, p * TESTS_RUN),
        })
    return pd.DataFrame(rows).sort_values("same_seed_rho", ascending=False, ignore_index=True)


def save_chart(table: pd.DataFrame, path: Path) -> None:
    set_project_theme()
    fig, ax = plt.subplots(figsize=(10, 6.4))
    fig.subplots_adjust(left=0.285, right=0.82, top=0.79, bottom=0.075)
    y = np.arange(len(table))[::-1]
    ring = {"markeredgecolor": PROJECT_PALETTE["deep_ocean"], "markeredgewidth": 1.5, "linestyle": "none"}
    ax.hlines(y, table["same_seed_rho"], table["all_teams_rho"], color=PROJECT_PALETTE["storm"], linewidth=1.5)
    ax.plot(table["all_teams_rho"], y, "o", markersize=9, color=PROJECT_PALETTE["lake_blue"], label="All teams", **ring)
    ax.errorbar(table["same_seed_rho"], y, xerr=[table["same_seed_rho"] - table["same_seed_ci_low"],
                table["same_seed_ci_high"] - table["same_seed_rho"]], fmt="o", markersize=11, elinewidth=3,
                color=PROJECT_PALETTE["fog"], label="Teams on the same seed line, with 95% interval", **ring)
    ax.axvline(0, color=PROJECT_PALETTE["steel"], linewidth=1.5, linestyle=(0, (4, 3)), zorder=0)

    clears = table["same_seed_p_corrected"] < 0.05
    ax.set_yticks(y, table["statistic"])
    for tick, bold in zip(ax.get_yticklabels(), clears):
        tick.set(color=PROJECT_PALETTE["fog"], fontsize=11.5, fontweight="bold" if bold else "normal")
    for x, column, head in ((1.115, "all_teams_rho", "All\nteams"), (1.245, "same_seed_rho", "Same\nseed")):
        ax.text(x, 1.015, head, transform=ax.transAxes, ha="right", va="bottom", fontsize=10.5,
                color=PROJECT_PALETTE["sky_blue"])
        for row, value, bold in zip(y, table[column], clears):
            ax.text(x, row, f"{value:+.2f}", transform=ax.get_yaxis_transform(), ha="right", va="center_baseline",
                    fontsize=11.5, fontweight="bold" if bold else "normal")
    ax.set_xlim(-0.2, 0.68)
    ax.set_xticks([0, 0.2, 0.4, 0.6], ["0", "+0.2", "+0.4", "+0.6"])
    ax.tick_params(length=0)
    ax.tick_params(axis="x", labelsize=11, labelcolor=PROJECT_PALETTE["sky_blue"])
    ax.grid(axis="x")
    ax.grid(axis="y", visible=False)
    ax.set_axisbelow(True)
    for side in ax.spines.values():
        side.set_visible(False)
    legend = ax.legend(loc="lower left", bbox_to_anchor=(-0.02, 1.0), ncols=2, frameon=False, fontsize=11, handletextpad=0.4)
    for text in legend.get_texts():
        text.set_color(PROJECT_PALETTE["fog"])

    fig.text(0.022, 0.945, "Team statistics and NCAA tournament finish, with and without seed", fontsize=17, fontweight="bold")
    fig.text(0.022, 0.895, "Average yearly rank correlation, 2008 to 2026. Bold rows clear a correction for all "
             f"{TESTS_RUN} tests run.", fontsize=11.5, color=PROJECT_PALETTE["sky_blue"])
    apply_report_background(fig, [ax])
    path.parent.mkdir(parents=True, exist_ok=True)
    fig.savefig(path, dpi=160)
    plt.close(fig)


def main() -> int:
    argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter).parse_args()
    teams = pd.read_csv(REPO_ROOT / "data/processed/cbb_training_clean.csv")
    teams = teams[teams["round"].notna()].assign(finish_depth=lambda d: d["round"] + 1)
    table = trait_table(teams)
    write_csv(table.round(6), REPO_ROOT / "reports/robustness/team_traits_vs_finish.csv")
    save_chart(table, REPO_ROOT / "reports/figures/team_traits_vs_finish.png")
    print(table.round(4).to_string(index=False))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
