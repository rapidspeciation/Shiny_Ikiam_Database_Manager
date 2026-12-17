"""Model-independent tests and an opt-in acceptance test against installed assets."""
import os
import sys
import tempfile
import unittest
from pathlib import Path
from unittest.mock import patch

import numpy as np

sys.path.insert(0, str(Path(__file__).resolve().parent))
import server_3m as model


class TestPooling(unittest.TestCase):
    def test_modes(self):
        with tempfile.TemporaryDirectory() as root, patch.dict(os.environ):
            os.environ.pop("SERVER_CLS_MODE", None)
            self.assertFalse(model.enabled(root))
            (Path(root) / "server_3m").mkdir()
            self.assertTrue(model.enabled(root))
            os.environ["SERVER_CLS_MODE"] = "m3_legacy"
            self.assertFalse(model.enabled(root))
            os.environ["SERVER_CLS_MODE"] = "mistyped"
            with self.assertRaises(ValueError):
                model.enabled(root)

    def test_pool_before_normalizing_and_masking(self):
        class Head:
            def run(self, names, inputs):
                return [np.log(inputs["features"])]
        m = model.ThreeModel.__new__(model.ThreeModel)
        m.q = .35
        m.heads = {k: Head() for k in ("bio", "w1c", "d2l")}
        m.temperatures = [1., 1., .97]
        m.raw_species = np.array([0, 0, 1, 2])
        m.count_mask = np.array([True, True, False])
        feat = {"bio": np.array([[.1, .3, .5, .1]]), "w1c": np.array([[.4, .4, .1, .1]]),
                "d2l": np.array([[.2, .1, .4, .3]]) ** .97}
        raw = m.score(feat)
        expected = ((.4**.35 + .8**.35 + .3**.35) / 3) ** (1/.35)
        self.assertAlmostEqual(feat["pool"][0], expected)
        self.assertEqual(raw[-1], 0)
        self.assertAlmostEqual(sum(raw), 1.)
        self.assertAlmostEqual(sum(raw[:2]), expected / sum(feat["pool"]))


if __name__ == "__main__":
    unittest.main()
