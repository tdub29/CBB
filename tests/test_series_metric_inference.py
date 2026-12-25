import numpy as np
import pandas as pd
import pytest

from scripts.topics.series_metric_inference import holm, rho, sign_flip


def test_adjust_for_seed_before_ranking():
    rows = pd.DataFrame({
        "seed": [1, 1, 1, 2, 2, 2],
        "x": [100, 101, 102, 7, 8, 9],
        "finish_depth": [7, 6, 5, 3, 2, 1],
    })
    assert rho(rows, "raw") > 0
    assert rho(rows, "within_seed") == pytest.approx(-1)


def test_exact_sign_flip_and_holm_in_original_order():
    assert sign_flip(np.array([1.0, 2.0, 3.0])) == 0.25
    assert holm(np.array([0.20, 0.01, 0.015, 0.14])) == pytest.approx([0.28, 0.04, 0.045, 0.28])
