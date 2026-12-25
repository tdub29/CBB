"""Chart of the game model's log loss against T-Rank's, season by season."""

from __future__ import annotations

from pathlib import Path

import matplotlib.pyplot as plt
import pandas as pd

from src.visualization.palette import PROJECT_PALETTE, apply_report_background, set_project_theme


def save_season_comparison(
    seasons: pd.DataFrame, average: tuple[float, float, float], averaged: tuple[int, int], path: Path
) -> None:
    """Draw each season's log loss difference and the average over the first to last `averaged` season.

    The average is given as (mean, low, high). Seasons outside its range are drawn as open markers.
    """
    set_project_theme()
    fig, ax = plt.subplots(figsize=(10, 5.4))
    fig.subplots_adjust(left=0.09, right=0.98, top=0.82, bottom=0.12)
    ring = {"markeredgecolor": PROJECT_PALETTE["deep_ocean"], "markeredgewidth": 1.5, "capsize": 0}

    in_average = seasons["season"].between(*averaged)
    open_marker = {"markerfacecolor": PROJECT_PALETTE["deep_ocean"], "markeredgecolor": PROJECT_PALETTE["lake_blue"],
                   "markeredgewidth": 2, "capsize": 0}
    for shown, style in ((seasons[in_average], ring), (seasons[~in_average], open_marker)):
        diff = shown["log_loss_difference"]
        ax.errorbar(
            shown.index, diff, yerr=[diff - shown["log_loss_ci_low"], shown["log_loss_ci_high"] - diff],
            fmt="o", markersize=9, linewidth=2, color=PROJECT_PALETTE["lake_blue"], **style,
        )
    for x in seasons.index[~in_average]:
        ax.text(x, seasons.loc[x, "log_loss_ci_low"] - 0.0006, "scored first,\nnot averaged", ha="center", va="top",
                fontsize=9.5, color=PROJECT_PALETTE["sky_blue"])
    mean, low, high = average
    end = len(seasons) + 0.4
    ax.axvline(len(seasons) - 0.3, color=PROJECT_PALETTE["storm"], linewidth=1)
    ax.errorbar(end, mean, yerr=[[mean - low], [high - mean]], fmt="o", markersize=12, linewidth=4,
                color=PROJECT_PALETTE["fog"], **ring)
    ax.annotate(f"{mean:.4f}", (end, mean), xytext=(12, 0), textcoords="offset points", va="center",
                fontsize=12, fontweight="bold")

    ax.axhline(0, color=PROJECT_PALETTE["steel"], linewidth=1.5, linestyle=(0, (4, 3)), zorder=0)
    ax.set_xlim(-0.6, len(seasons) + 1.7)
    ax.set_ylim(-0.0225, 0.0105)
    ax.set_xticks([*range(len(seasons)), end], [*seasons["season"].astype(str), "{}\nto {}".format(*averaged)])
    ax.set_yticks([-0.02, -0.015, -0.01, -0.005, 0, 0.005, 0.01],
                  ["-0.020", "-0.015", "-0.010", "-0.005", "0", "+0.005", "+0.010"])
    ax.tick_params(length=0, labelsize=11, labelcolor=PROJECT_PALETTE["sky_blue"])
    ax.grid(axis="y")
    ax.set_axisbelow(True)
    for side in ax.spines.values():
        side.set_visible(False)
    for y, label, align in ((0.0097, "T-Rank better", "top"), (-0.0219, "Game model better", "bottom")):
        ax.text(-0.5, y, label, va=align, fontsize=11, color=PROJECT_PALETTE["sky_blue"], fontweight="bold")

    fig.text(0.022, 0.94, "Game model against T-Rank: log loss by season", fontsize=17, fontweight="bold")
    fig.text(0.022, 0.878, "Walk-forward backtest, game model minus T-Rank per late-season game. Bars are 95% intervals. 2020 is left out.",
             fontsize=11.5, color=PROJECT_PALETTE["sky_blue"])
    apply_report_background(fig, [ax])
    path.parent.mkdir(parents=True, exist_ok=True)
    fig.savefig(path, dpi=160)
    plt.close(fig)
