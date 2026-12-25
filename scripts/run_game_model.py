"""Backtest the game model, compare it with T-Rank and fit the weights for the 2027 season.

    python scripts/run_game_model.py backtest   # forecast 2016 to 2026, each season from earlier seasons only
    python scripts/run_game_model.py compare    # score those forecasts against T-Rank's saved pregame percentages
    python scripts/run_game_model.py fit        # refit the 2027 weights and check them against the saved file

The inputs are not in this repository. data/external/kaggle/README.md and data/external/trank_pregame/README.md
say which files to download and where to put them.
"""

from __future__ import annotations

import argparse
import json
import os
import sys
from pathlib import Path

os.environ.setdefault("OPENBLAS_NUM_THREADS", "1")  # the linear systems are small, so more threads only slow them down

import pandas as pd  # noqa: E402

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))

from src.frozen_inputs import write_csv  # noqa: E402
from src.game_model.data import KAGGLE_DIR, ROOT, MissingInput, load_games, load_rankings  # noqa: E402
from src.game_model.evaluation import pooled_comparison, season_comparison  # noqa: E402
from src.game_model.features import SYSTEMS, build_features  # noqa: E402
from src.game_model.model import fit_season, walk_forward  # noqa: E402
from src.game_model.trank import TRANK_DIR, load_pregame_lines, match_games  # noqa: E402
from src.visualization.season_comparison import save_season_comparison  # noqa: E402

FORECASTS = ROOT / "data/interim/game_model/forecasts.csv"
REPORTS = ROOT / "reports/game_model"
FIGURE = ROOT / "reports/figures/game_model_vs_trank.png"
WEIGHTS = ROOT / "models/game_model_2027.json"
WEIGHTS_TOLERANCE = 1e-6


def features(kaggle_dir: Path) -> pd.DataFrame:
    """Late-season games with every feature the model uses."""
    return build_features(load_games(kaggle_dir), load_rankings(kaggle_dir, SYSTEMS))


def write_json(path: Path, content: dict) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(json.dumps(content, indent=2) + "\n", encoding="utf-8", newline="\n")


def rounded(value):
    """The same nested content with floats at 10 decimals, so that a rerun gives the same file."""
    if isinstance(value, dict):
        return {k: rounded(v) for k, v in value.items()}
    return round(value, 10) if isinstance(value, float) else value


def backtest(flags: argparse.Namespace) -> None:
    forecasts, settings = walk_forward(features(flags.kaggle_dir))
    write_csv(forecasts, FORECASTS)
    print(settings.to_string(index=False))
    print(f"{len(forecasts):,} forecasts written to {FORECASTS}")


def compare(flags: argparse.Namespace) -> None:
    if not FORECASTS.is_file():
        raise MissingInput(f"{FORECASTS} is missing; run the backtest command first.")
    forecasts = pd.read_csv(FORECASTS, float_precision="round_trip")
    lines = load_pregame_lines(flags.trank_dir, flags.kaggle_dir, sorted(forecasts.Season.unique()))
    matched = match_games(forecasts, lines, load_games(flags.kaggle_dir))
    to_2025 = matched[matched.Season.le(2025)]
    summary = {
        "difference": "model minus T-Rank, each season counted once; negative favors the model",
        "seasons_2016_to_2025": pooled_comparison(to_2025),
        "seasons_2016_to_2026": pooled_comparison(matched),
        "sensitivity_checks_2016_to_2025": {
            "added_schools_and_venue_differences_included": pooled_comparison(
                to_2025, ("compared", "venue differs", "school name added later")),
            "trank_percentage_unrounded_where_possible": pooled_comparison(to_2025, trank="p_trank_unrounded"),
            "without_2016_to_2018": pooled_comparison(to_2025[to_2025.Season.ge(2019)]),
        },
    }
    by_season = season_comparison(matched[matched.status.eq("compared")]).round(10)
    write_csv(by_season, REPORTS / "season_comparison.csv")
    write_json(REPORTS / "summary.json", rounded(summary))
    overall = summary["seasons_2016_to_2026"]["log_loss"]
    save_season_comparison(by_season, (overall["difference"], overall["ci_low"], overall["ci_high"]), FIGURE)
    print(by_season.round(4).to_string(index=False))
    for seasons in ("seasons_2016_to_2025", "seasons_2016_to_2026"):
        r, loss = summary[seasons], summary[seasons]["log_loss"]
        print(f"{seasons}: {r['games']:,} games, log loss {loss['model']:.4f} against T-Rank's {loss['trank']:.4f}, "
              f"difference {loss['difference']:.4f} ({loss['ci_low']:.4f} to {loss['ci_high']:.4f})")


def fit(flags: argparse.Namespace) -> None:
    """The saved 2027 weights are fixed before that season is played, so an existing file is checked, never replaced."""
    model = fit_season(features(flags.kaggle_dir), 2027)
    if not WEIGHTS.is_file():
        write_json(WEIGHTS, model)
        print(f"Weights from {model['training_games']:,} games written to {WEIGHTS}")
        return
    saved = json.loads(WEIGHTS.read_text(encoding="utf-8"))
    new, old = model.pop("coefficients"), saved.pop("coefficients")
    if model != saved or new.keys() != old.keys():
        sys.exit(f"The refit has other settings or training games than {WEIGHTS}, which was left as it is.")
    gap = max(abs(new[name] - old[name]) for name in old)
    if gap > WEIGHTS_TOLERANCE:
        sys.exit(f"The refit weights differ from {WEIGHTS} by up to {gap:.1e}; the file was left as it is.")
    print(f"The refit on {model['training_games']:,} games matches {WEIGHTS}; largest weight difference {gap:.1e}")


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    commands = parser.add_subparsers(dest="command", required=True)
    for run in (backtest, compare, fit):
        command = commands.add_parser(run.__name__)
        command.set_defaults(run=run)
        command.add_argument("--kaggle-dir", type=Path, default=KAGGLE_DIR)
        if run is compare:
            command.add_argument("--trank-dir", type=Path, default=TRANK_DIR)
    flags = parser.parse_args()
    try:
        flags.run(flags)
    except MissingInput as error:
        sys.exit(str(error))


if __name__ == "__main__":
    main()
