"""The 2026 input check, which `score` also runs near its end, works in a fresh clone."""

from __future__ import annotations

import pandas as pd
import pytest

import scripts.sensitivity_2026_inputs as check


class Loaded(Exception):
    pass


def test_scratch_file_works_without_the_folder_and_is_removed(tmp_path, monkeypatch) -> None:
    training = pd.DataFrame({"year": [2025, 2026]})

    def load_inputs(args):
        assert pd.read_csv(args.training_csv).equals(training)
        raise Loaded

    monkeypatch.setattr(check, "REPO_ROOT", tmp_path)
    monkeypatch.setattr(check.rpc, "load_inputs", load_inputs)
    with pytest.raises(Loaded):
        check.frozen_test(training)
    assert list((tmp_path / "data/interim").iterdir()) == []
