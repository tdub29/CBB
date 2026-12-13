"""Measure historical finish associations from a tabulated team-season candidate inventory."""

from __future__ import annotations

import argparse
from functools import lru_cache
from pathlib import Path
import sys

import numpy as np
import pandas as pd
from scipy.stats import spearmanr, t

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from src.frozen_inputs import write_csv

ALPHA = 0.05
WINDOWS = (2025, 2026)
MODES = ("raw", "within_seed")
FIRST_YEAR = 2008
ABSENT_YEAR = 2020


def rho(rows, mode):
    values = rows[["x", "finish_depth"]]
    if mode == "within_seed":
        values = values - values.groupby(rows["seed"]).transform("mean")
    return float(spearmanr(values["x"], values["finish_depth"]).statistic)


@lru_cache(maxsize=1)
def signs(groups):
    return ((np.arange(2**groups, dtype=np.uint32)[:, None] >> np.arange(groups)) & 1).astype(np.int8) * 2 - 1


def sign_flip(values):
    observed = abs(values.sum())
    draws = signs(len(values)) @ values
    return np.mean(np.abs(draws) >= observed - 1e-12)


def interval(estimate, se, groups, alpha):
    half = t.isf(alpha / 2, groups - 1) * se
    return estimate - half, estimate + half


def holm(values):
    order = np.argsort(values, kind="stable")
    result = np.empty(len(values))
    result[order] = np.minimum(1, np.maximum.accumulate(values[order] * np.arange(len(values), 0, -1)))
    return result


def analyze(rows, definitions):
    ids = ["topic", "metric"]
    required = ids + ["team", "year", "seed", "finish_depth", "x"]
    if rows[required].isna().any().any() or not np.isfinite(rows[["year", "seed", "finish_depth", "x"]]).all().all():
        raise ValueError("Input rows must have finite numeric values and nonmissing keys")
    if (rows.duplicated(ids + ["team", "year"]).any() or
            not rows["year"].isin(set(range(FIRST_YEAR, max(WINDOWS) + 1)) - {ABSENT_YEAR}).all() or
            not rows["seed"].isin(range(1, 17)).all() or not rows["finish_depth"].isin(range(1, 8)).all()):
        raise ValueError("Duplicate team-season or invalid tournament label")
    if rows.groupby(["year", "team"])[["seed", "finish_depth"]].nunique().gt(1).any().any():
        raise ValueError("Tournament labels differ across candidates")
    family = definitions.loc[definitions["role"].ne("context"), ids]
    if family.empty or family.duplicated().any() or set(family.itertuples(index=False, name=None)) != set(
        rows.groupby(ids).groups
    ):
        raise ValueError("Declared candidate family and data differ")
    summaries, by_year = [], []
    family_size = len(family) * len(WINDOWS) * len(MODES)
    for (topic, metric), frame in rows.groupby(ids, sort=True):
        for mode in MODES:
            seasons = pd.DataFrame(
                [(year, len(group), rho(group, mode)) for year, group in frame.groupby("year")],
                columns=["year", "n", "rho"],
            )
            if not np.isfinite(seasons["rho"]).all():
                raise ValueError(f"Undefined season correlation for {topic}/{metric}/{mode}")
            by_year.append(seasons.assign(topic=topic, metric=metric, mode=mode))
            for end in WINDOWS:
                block = seasons[seasons["year"].le(end)]
                values = block["rho"].to_numpy()
                groups = len(values)
                if not 3 <= groups <= 18:
                    raise ValueError("Expected 3 to 18 tournament effects")
                estimate = values.mean()
                se = values.std(ddof=1) / np.sqrt(groups)
                if se == 0:
                    raise ValueError(f"Invariant tournament effects for {topic}/{metric}/{mode}")
                lo, hi = interval(estimate, se, groups, ALPHA)
                family_lo, family_hi = interval(estimate, se, groups, ALPHA / family_size)
                leave_one_out = (values.sum() - values) / (groups - 1)
                summaries.append({
                    "topic": topic, "metric": metric, "mode": mode, "first_year": int(block["year"].min()),
                    "last_year": end, "n": int(block["n"].sum()), "G": groups, "equal_tournament_rho": estimate,
                    "pooled_rho": rho(frame[frame["year"].le(end)], mode), "ci_lo": lo, "ci_hi": hi,
                    "simultaneous_lo": family_lo, "simultaneous_hi": family_hi,
                    "p_t": 2 * t.sf(abs(estimate / se), groups - 1), "p_sign_flip": sign_flip(values),
                    "loo_min": leave_one_out.min(), "loo_max": leave_one_out.max(),
                    "positive_tournaments": int((values > 0).sum()),
                    "lag1_r": np.corrcoef(values[:-1], values[1:])[0, 1],
                })
    result = pd.DataFrame(summaries)
    result["family_size"] = family_size
    result["p_t_holm"] = holm(result["p_t"].to_numpy())
    result["p_sign_flip_holm"] = holm(result["p_sign_flip"].to_numpy())
    result["passes_exploratory_rule"] = (
        (result["p_t_holm"] < ALPHA) & (result["p_sign_flip_holm"] < ALPHA)
        & (result["loo_min"] * result["loo_max"] > 0)
    )
    result["evidence_status"] = "exploratory"
    return result, pd.concat(by_year, ignore_index=True)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--prepared", type=Path, required=True)
    parser.add_argument("--out", type=Path, required=True)
    args = parser.parse_args()
    rows = pd.read_csv(args.prepared / "analysis_rows.csv")
    definitions = pd.read_csv(args.prepared / "metric_definitions.csv")
    results, by_year = analyze(rows, definitions)
    args.out.mkdir(parents=True)
    write_csv(results, args.out / "inference.csv")
    write_csv(by_year, args.out / "tournament_effects.csv")


if __name__ == "__main__":
    main()
