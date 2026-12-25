"""Chart of a model's score against a benchmark's, season by season."""

from __future__ import annotations

from pathlib import Path

import matplotlib.pyplot as plt
import pandas as pd

from src.visualization.palette import PROJECT_PALETTE, apply_report_background, set_project_theme


def save_season_comparison(
    seasons: pd.DataFrame, average: tuple[float, float, float], path: Path, *,
    title: str, subtitle: str, average_label: str, above: str, below: str,
) -> None:
    """Draw each season's difference (model minus benchmark) and the average, given as (mean, low, high).

    ``seasons`` has ``season`` and ``difference``, plus ``low`` and ``high`` if each season has its own interval.
    """
    set_project_theme()
    fig, ax = plt.subplots(figsize=(10, 5.4))
    fig.subplots_adjust(left=0.09, right=0.98, top=0.82, bottom=0.12)
    ring = {"markeredgecolor": PROJECT_PALETTE["deep_ocean"], "markeredgewidth": 1.5, "capsize": 0}

    diff = seasons["difference"]
    ax.errorbar(
        range(len(seasons)), diff,
        yerr=[diff - seasons["low"], seasons["high"] - diff] if "low" in seasons else None,
        fmt="o", markersize=9, linewidth=2, color=PROJECT_PALETTE["lake_blue"], **ring,
    )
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
    ax.set_xticks([*range(len(seasons)), end], [*seasons["season"].astype(str), average_label])
    ax.set_yticks([-0.02, -0.015, -0.01, -0.005, 0, 0.005, 0.01],
                  ["-0.020", "-0.015", "-0.010", "-0.005", "0", "+0.005", "+0.010"])
    ax.tick_params(length=0, labelsize=11, labelcolor=PROJECT_PALETTE["sky_blue"])
    ax.grid(axis="y")
    ax.set_axisbelow(True)
    for side in ax.spines.values():
        side.set_visible(False)
    for y, label, align in ((0.0097, above, "top"), (-0.0219, below, "bottom")):
        ax.text(-0.5, y, label, va=align, fontsize=11, color=PROJECT_PALETTE["sky_blue"], fontweight="bold")

    fig.text(0.022, 0.94, title, fontsize=17, fontweight="bold")
    fig.text(0.022, 0.878, subtitle, fontsize=11.5, color=PROJECT_PALETTE["sky_blue"])
    apply_report_background(fig, [ax])
    path.parent.mkdir(parents=True, exist_ok=True)
    fig.savefig(path, dpi=160)
    plt.close(fig)
