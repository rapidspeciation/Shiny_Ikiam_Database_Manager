"""Run with IDENTIFIER_TEST_ROOT and IDENTIFIER_TEST_PHOTOS on the deployment host."""
import os
import sys
import unittest
from pathlib import Path
from unittest.mock import patch

import numpy as np

sys.path.insert(0, str(Path(__file__).resolve().parent))
with patch.object(sys, "argv", ["worker", "--dir", "/nonexistent"]):
    import worker
import server_3m


@unittest.skipUnless(os.environ.get("IDENTIFIER_TEST_ROOT"), "needs installed identifier and DEV photos")
class TestInstalled(unittest.TestCase):
    def test_contract_and_rollback(self):
        root = os.environ["IDENTIFIER_TEST_ROOT"]
        photos = Path(os.environ["IDENTIFIER_TEST_PHOTOS"])
        adult = str(photos / "adult.jpg")
        for mode in ("3m_fp32", "m3_legacy"):
            with patch.dict(os.environ, SERVER_CLS_MODE=mode):
                m = worker.Identifier(root, worker.ARGS.encoder, 3)
                a = m.identify(adult)
                self.assertTrue(a["species"])
                self.assertEqual(a["head"], server_3m.HEAD if mode == "3m_fp32" else worker.FUSION_ONNX_HEAD_ID)
                if mode == "3m_fp32":
                    self.assertIsNone(m.w1d_sess)
                    self.assertIsNone(m.head_onnx_sess)
                    self.assertEqual(a["life_stage"]["flag"], None)
                    self.assertEqual(a["fieldSex"]["gateP"], a["displayConfidence"]["species"])
                    f, _ = m.feature(Path(adult).read_bytes())
                    merged = m._merged_probs(f)
                    self.assertEqual(len(merged), 15300)
                    self.assertAlmostEqual(merged.sum(), 1)
                    self.assertTrue((m.weights("East") < 1).any())
                    top = a["species"][0][0]
                    self.assertAlmostEqual(m.species_noprior(f, top, merged),
                                           worker._eval_beta_display(f["pool"][m.sp_index[top]], server_3m.BETA))
                    self.assertAlmostEqual(np.linalg.norm(m._combine_features([f, f])["bio"]), 1., places=5)
                    self.assertTrue(np.array_equal(m._combine_features([f, f])["d2l"], f["d2l"]))
                    paths = [adult, str(photos / "moth.jpg"), adult]
                    job = {"op": "specimen", "photos": [{"key": str(j), "path": p} for j, p in enumerate(paths)]}
                    self.assertEqual(m.specimen(job, None)["combined"]["used"], ["0", "1"])
                    self.assertTrue(m.identify(str(photos / "fallback.jpg"))["attnRecrop"])
                res = m.predict_raw(str(photos / "caterpillar.jpg"))
                self.assertEqual(res["immature_id"]["stage"], "larva")
                self.assertEqual(res["life_stage"]["flag"], "immature")
                self.assertEqual(res["head"], a["head"])
                self.assertAlmostEqual(sum(p for _, p in res["full_leaves"]), 1.)
                del m


if __name__ == "__main__":
    unittest.main()
