"""Unit, golden parity, routing, kill-switch, and worker integration tests for ImmLep-v1."""

from __future__ import annotations

import importlib.util
import io
import json
import os
import shutil
import sys
import tempfile
import unittest
from pathlib import Path

import numpy as np
import onnxruntime as ort
from PIL import Image

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
import immature_id as imm_mod  # noqa: E402

STAGE_DIR = Path("/home/manuel/agent-work/immature_deploy_20261205/hf_stage/immature_v1")
GOLDEN_PATH = Path("/home/manuel/agent-work/immature_deploy_20261205/test_fixtures/immature_golden_20.json")


class TestImmatureRoutingAndKillSwitch(unittest.TestCase):
    def test_kill_switch_values(self):
        for off in ("0", "false", "FALSE", "False", "off", "OFF", "no", "NO", "  off  "):
            self.assertFalse(imm_mod.is_immature_id_enabled({"IMMATURE_ID": off}), off)
        for on in ("1", "true", "on", "yes", ""):
            self.assertTrue(imm_mod.is_immature_id_enabled({"IMMATURE_ID": on}), on)
        self.assertTrue(imm_mod.is_immature_id_enabled({}))

    def test_route_life_stage_all_cases(self):
        # Adult -> skip
        r = imm_mod.route_life_stage([0.96, 0.01, 0.01, 0.01, 0.005, 0.005], 0.51)
        self.assertEqual(r, {"action": "skip", "result": None})

        # Larva trigger (>= 0.85)
        r = imm_mod.route_life_stage([0.02, 0.91, 0.05, 0.01, 0.005, 0.005], 0.51)
        self.assertEqual(r["action"], "run")
        self.assertEqual(r["stage"], "larva")
        self.assertAlmostEqual(r["route_score"], 0.96, places=6)

        # Pupa trigger (>= 0.85)
        r = imm_mod.route_life_stage([0.03, 0.06, 0.87, 0.02, 0.01, 0.01], 0.51)
        self.assertEqual(r["action"], "run")
        self.assertEqual(r["stage"], "pupa")
        self.assertAlmostEqual(r["route_score"], 0.93, places=6)

        # Combined larva + pupa >= 0.85 (boundary)
        r = imm_mod.route_life_stage([0.05, 0.43, 0.42, 0.05, 0.03, 0.02], 0.51)
        self.assertEqual(r["action"], "run")
        self.assertEqual(r["stage"], "larva")
        self.assertAlmostEqual(r["route_score"], 0.85, places=6)

        # Deterministic tie-break in class order: larva before pupa
        r = imm_mod.route_life_stage([0.04, 0.45, 0.45, 0.02, 0.02, 0.02], 0.51)
        self.assertEqual(r["action"], "run")
        self.assertEqual(r["stage"], "larva")

        # Sub-threshold larva+pupa (< 0.85) -> skip
        r = imm_mod.route_life_stage([0.10, 0.50, 0.34, 0.02, 0.02, 0.02], 0.51)
        self.assertEqual(r, {"action": "skip", "result": None})

        # Egg above not_adult threshold -> unsupported_stage
        r = imm_mod.route_life_stage([0.10, 0.04, 0.02, 0.80, 0.02, 0.02], 0.51)
        self.assertEqual(r["action"], "unsupported_egg")
        self.assertEqual(
            r["result"],
            {
                "triggered": False,
                "stage": "egg",
                "decision_rank": "unsupported_stage",
                "model_version": "immlep_v1_c1_s101_int8",
                "abstain_reason": "unsupported_stage",
            },
        )

        # Egg below not_adult threshold -> skip
        r = imm_mod.route_life_stage([0.45, 0.02, 0.01, 0.48, 0.02, 0.02], 0.60)
        self.assertEqual(r, {"action": "skip", "result": None})

        # Label and prep -> skip
        self.assertEqual(imm_mod.route_life_stage([0.01, 0.01, 0.01, 0.01, 0.95, 0.01], 0.51)["action"], "skip")
        self.assertEqual(imm_mod.route_life_stage([0.01, 0.01, 0.01, 0.01, 0.01, 0.95], 0.51)["action"], "skip")

    def test_crop_center70_tensor_and_exif(self):
        # Non-square 200x100 RGB image: center-70% is 140x70, letterboxed on 140x140 grey(128)
        im = Image.new("RGB", (200, 100), (255, 0, 0))
        x = imm_mod.crop_center70_tensor(im)
        self.assertEqual(x.shape, (1, 3, 224, 224))
        self.assertEqual(x.dtype, np.float32)
        # Top row is grey (128, 128, 128) letterbox padding
        grey_r = (128.0 / 255.0 - imm_mod.BIOCLIP_MEAN[0]) / imm_mod.BIOCLIP_STD[0]
        self.assertAlmostEqual(float(x[0, 0, 0, 112]), grey_r, places=4)
        # Center pixel is red (255, 0, 0)
        red_r = (1.0 - imm_mod.BIOCLIP_MEAN[0]) / imm_mod.BIOCLIP_STD[0]
        self.assertAlmostEqual(float(x[0, 0, 112, 112]), red_r, places=4)

        # EXIF orientation 6 (90 deg CW): stored 100x200 becomes 200x100 upright
        exif = Image.Exif()
        exif[274] = 6
        buf = io.BytesIO()
        Image.new("RGB", (100, 200), (10, 200, 30)).save(buf, format="JPEG", exif=exif)
        upright = imm_mod.open_exif_rgb(buf.getvalue())
        self.assertEqual(upright.size, (200, 100))

    def test_transparent_png_composited_on_black_before_center70(self):
        # 60x40 RGBA PNG with 4 quadrants inside the center-70% crop (42x28, x in [9,51), y in [6,34)):
        #   TL: fully transparent red (255, 0, 0, 0) -> must become black (0, 0, 0)
        #   TR: Sol's semi-transparent pixel (201, 41, 77, 13) -> (10, 2, 4)
        #   BL: semi-transparent green (20, 200, 80, 64) -> (5, 50, 20)
        #   BR: opaque blue (10, 40, 220, 255) -> (10, 40, 220)
        W, H = 60, 40
        arr = np.zeros((H, W, 4), dtype=np.uint8)
        arr[: H // 2, : W // 2] = (255, 0, 0, 0)
        arr[: H // 2, W // 2 :] = (201, 41, 77, 13)
        arr[H // 2 :, : W // 2] = (20, 200, 80, 64)
        arr[H // 2 :, W // 2 :] = (10, 40, 220, 255)
        rgba_im = Image.fromarray(arr, mode="RGBA")
        buf = io.BytesIO()
        rgba_im.save(buf, format="PNG")

        rgb_from_bytes = imm_mod.open_exif_rgb(buf.getvalue())
        self.assertEqual(rgb_from_bytes.mode, "RGB")
        self.assertEqual(rgb_from_bytes.getpixel((15, 10)), (0, 0, 0))
        self.assertEqual(rgb_from_bytes.getpixel((45, 10)), (10, 2, 4))
        self.assertEqual(rgb_from_bytes.getpixel((15, 30)), (5, 50, 20))
        self.assertEqual(rgb_from_bytes.getpixel((45, 30)), (10, 40, 220))

        x_bytes = imm_mod.crop_center70_tensor(rgb_from_bytes)
        x_direct = imm_mod.crop_center70_tensor(rgba_im)
        np.testing.assert_allclose(x_bytes, x_direct, atol=1e-6)
        # Letterbox padding at top row stays neutral grey (128, 128, 128)
        grey_r = (128.0 / 255.0 - imm_mod.BIOCLIP_MEAN[0]) / imm_mod.BIOCLIP_STD[0]
        self.assertAlmostEqual(float(x_bytes[0, 0, 0, 112]), grey_r, places=4)
        # Sample inside top-left quadrant of the 42x28 letterboxed image (row 70, col 56) -> black (0, 0, 0)
        blk_r = (0.0 - imm_mod.BIOCLIP_MEAN[0]) / imm_mod.BIOCLIP_STD[0]
        blk_g = (0.0 - imm_mod.BIOCLIP_MEAN[1]) / imm_mod.BIOCLIP_STD[1]
        blk_b = (0.0 - imm_mod.BIOCLIP_MEAN[2]) / imm_mod.BIOCLIP_STD[2]
        self.assertAlmostEqual(float(x_bytes[0, 0, 70, 56]), blk_r, places=4)
        self.assertAlmostEqual(float(x_bytes[0, 1, 70, 56]), blk_g, places=4)
        self.assertAlmostEqual(float(x_bytes[0, 2, 70, 56]), blk_b, places=4)


class TestImmatureGoldenParityAndFailClosed(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not STAGE_DIR.is_dir() or not GOLDEN_PATH.is_file():
            raise unittest.SkipTest("Staged immature_v1 artifacts or golden fixture not present")
        cls.ident = imm_mod.ImmatureIdentifier(STAGE_DIR, verify_sha=True)
        cls.golden = json.loads(GOLDEN_PATH.read_text(encoding="utf-8"))

    def test_golden_20_exact_parity(self):
        items = self.golden["items"]
        self.assertEqual(len(items), 20)
        max_diff = 0.0
        seen_ranks = set()
        for idx, it in enumerate(items):
            res = self.ident.predict_feature(it["feat"], stage=it["stage"], route_score=0.95)
            exp = it["expected"]
            seen_ranks.add(res["decision_rank"])

            self.assertTrue(res["triggered"])
            self.assertEqual(res["stage"], it["stage"])
            self.assertEqual(res["route_score"], 0.95)
            self.assertEqual(res["decision_rank"], exp["decision_rank"], f"item {idx}")
            self.assertEqual(res["family"]["name"], exp["family"], f"item {idx}")
            self.assertEqual(res["genus"]["name"], exp["genus"], f"item {idx}")
            self.assertEqual(res["species"]["name"], exp["species"], f"item {idx}")
            self.assertEqual([g["name"] for g in res["top3_genera"]], exp["top3_genera"], f"item {idx}")
            self.assertEqual(res["top3_genera"][0]["prob"], res["genus"]["prob"])
            self.assertEqual(res["top3_genera"][0]["raw_prob"], res["genus"]["raw_prob"])
            self.assertEqual(res["top3_genera"][0]["family"], res["family"]["name"])
            self.assertEqual(res["cutoffs"], {"species": 0.9, "genus": 0.85, "family": 0.85})
            self.assertEqual(res["model_version"], "immlep_v1_c1_s101_int8")
            self.assertEqual(
                res["abstain_reason"],
                "below_family_threshold" if exp["decision_rank"] == "abstain" else None,
            )
            # Top-down monotonicity: species <= genus <= family
            self.assertLessEqual(res["species"]["prob"], res["genus"]["prob"])
            self.assertLessEqual(res["genus"]["prob"], res["family"]["prob"])

            diffs = [
                abs(res["family"]["raw_prob"] - exp["raw_p_fam"]),
                abs(res["genus"]["raw_prob"] - exp["raw_p_gen"]),
                abs(res["species"]["raw_prob"] - exp["raw_p_sp"]),
                abs(res["family"]["prob"] - exp["cal_p_fam"]),
                abs(res["genus"]["prob"] - exp["cal_p_gen"]),
                abs(res["species"]["prob"] - exp["cal_p_sp"]),
            ]
            max_diff = max(max_diff, max(diffs))
            self.assertLessEqual(max(diffs), 1e-4, f"item {idx} diff={max(diffs)}")

        self.assertEqual(seen_ranks, {"species", "genus", "family", "abstain"})
        self.assertLessEqual(max_diff, 1e-4)

    def test_taxonomy_coherence_audit_and_inconsistent_leaf_suppression(self):
        # Release audit: 847/852 leaves coherent, exact 5 GBIF-conflicting leaves suppressed
        self.assertEqual(self.ident.n_leaves, 852)
        self.assertEqual(self.ident.incompatible_leaves, frozenset({649, 719, 784, 806, 851}))
        self.assertEqual(self.ident.n_leaves - len(self.ident.incompatible_leaves), 847)
        incompat_gen_names = {self.ident.gen_names[g] for g in self.ident.incompatible_genera}
        self.assertEqual(incompat_gen_names, {"Sesia", "Psara", "Hygrochroa", "Anastrus"})

        # Dominant logit at leaf 649 (Sesiidae > Sesia > Biblis hyperia) and all 5 conflicting leaves
        for leaf in (649, 719, 784, 806, 851):
            logits = np.full(self.ident.n_leaves, -20.0, dtype=np.float64)
            logits[leaf] = 20.0
            res = self.ident.decode_logits(logits, stage="larva", route_score=0.96)
            self.assertEqual(res["decision_rank"], "abstain", f"leaf {leaf}")
            self.assertEqual(res["abstain_reason"], "inconsistent_taxonomy", f"leaf {leaf}")
            self.assertIsNone(res["family"], f"leaf {leaf}: family must be None")
            self.assertIsNone(res["genus"], f"leaf {leaf}: genus must be None")
            self.assertIsNone(res["species"], f"leaf {leaf}: species must be None")
            self.assertEqual(len(res["top3_genera"]), 3)
            for cand in res["top3_genera"]:
                self.assertNotIn(cand["name"], incompat_gen_names, f"leaf {leaf}: leaked {cand['name']}")

        # Mixed-mass Sol F1 test: 0.33 on conflicting leaf 649 (Sesiidae/Biblis hyperia) + 0.34 on coherent
        # Sesiidae leaf 839 + 0.33 on leaf 0 -> conflicting mass must NOT support confirmed Sesiidae (0.34 -> 75.29% < 85%)
        mixed = np.full(self.ident.n_leaves, -100.0, dtype=np.float64)
        mixed[649] = np.log(0.33)
        mixed[839] = np.log(0.34)
        mixed[0] = np.log(0.33)
        res_mixed = self.ident.decode_logits(mixed, stage="larva", route_score=0.95)
        self.assertEqual(res_mixed["decision_rank"], "abstain")
        self.assertEqual(res_mixed["abstain_reason"], "below_family_threshold")
        self.assertEqual(res_mixed["family"]["name"], "Sesiidae")
        self.assertAlmostEqual(res_mixed["family"]["raw_prob"], 0.34, places=4)
        self.assertAlmostEqual(res_mixed["family"]["prob"], 0.7529, places=4)
        self.assertLess(res_mixed["family"]["prob"], 0.85)
        self.assertNotIn("Sesia", [g["name"] for g in res_mixed["top3_genera"]])

        # Conflicting mass must NOT even pick the winning family: 0.06 on conflicting leaf 649 (Sesiidae) +
        # 0.46 on coherent Sesiidae leaf 839 + 0.48 on coherent Cossidae leaf 0 -> must select Cossidae (0.48 -> 0.8716)
        flip = np.full(self.ident.n_leaves, -100.0, dtype=np.float64)
        flip[649] = np.log(0.06)
        flip[839] = np.log(0.46)
        flip[0] = np.log(0.48)
        res_flip = self.ident.decode_logits(flip, stage="larva", route_score=0.95)
        self.assertEqual(res_flip["decision_rank"], "family")
        self.assertEqual(res_flip["family"]["name"], "Cossidae")
        self.assertAlmostEqual(res_flip["family"]["raw_prob"], 0.48, places=4)
        self.assertAlmostEqual(res_flip["family"]["prob"], 0.8716, places=4)

        # Even as a strong runner-up behind a coherent species, Sesia (leaf 649) must never appear in top3_genera
        logits = np.full(self.ident.n_leaves, -20.0, dtype=np.float64)
        logits[0] = 20.0
        logits[649] = 15.0
        res_runner = self.ident.decode_logits(logits, stage="pupa", route_score=0.95)
        self.assertEqual(res_runner["decision_rank"], "species")
        self.assertIsNone(res_runner["abstain_reason"])
        self.assertEqual(len(res_runner["top3_genera"]), 3)
        self.assertNotIn("Sesia", [g["name"] for g in res_runner["top3_genera"]])

    def test_fail_closed_missing_corrupt_and_kill_switch(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            # Missing directory -> None
            self.assertIsNone(imm_mod.load_immature_identifier(str(root), ort_module=ort))

            # Copy valid bundle
            dst = root / "immature_v1"
            shutil.copytree(STAGE_DIR, dst)

            # Kill-switch -> None (does not load)
            self.assertIsNone(imm_mod.load_immature_identifier(str(root), ort_module=ort, env={"IMMATURE_ID": "0"}))
            self.assertIsNone(imm_mod.load_immature_identifier(str(root), ort_module=ort, env={"IMMATURE_ID": "false"}))
            self.assertIsNone(imm_mod.load_immature_identifier(str(root), ort_module=ort, env={"IMMATURE_ID": "off"}))
            self.assertIsNone(imm_mod.load_immature_identifier(str(root), ort_module=ort, env={"IMMATURE_ID": "no"}))

            # Valid load works
            loaded = imm_mod.load_immature_identifier(str(root), ort_module=ort, env={})
            self.assertIsNotNone(loaded)

            # Corrupt 1 byte of calibrator -> fail-closed None
            cal_path = dst / "w2_calibrator_frozen.json"
            orig = cal_path.read_bytes()
            tampered = bytearray(orig)
            tampered[0] ^= 0x20
            cal_path.write_bytes(bytes(tampered))
            self.assertIsNone(imm_mod.load_immature_identifier(str(root), ort_module=ort, env={}))

            # Missing 1 file -> fail-closed None
            cal_path.unlink()
            self.assertIsNone(imm_mod.load_immature_identifier(str(root), ort_module=ort, env={}))


class TestWorkerIntegration(unittest.TestCase):
    """End-to-end test of worker.py Identifier.identify() & predict_raw() with real ImmatureIdentifier."""

    @classmethod
    def setUpClass(cls):
        if not STAGE_DIR.is_dir() or not GOLDEN_PATH.is_file():
            raise unittest.SkipTest("Staged immature_v1 artifacts or golden fixture not present")
        cls.golden = json.loads(GOLDEN_PATH.read_text(encoding="utf-8"))
        # Load worker.py safely without clobbering test runner stdout
        orig_argv = list(sys.argv)
        orig_stdout = sys.stdout
        orig_dup2 = os.dup2
        try:
            sys.argv = ["worker.py", "--dir", "/tmp", "--no-pin"]
            os.dup2 = lambda a, b: b  # keep test runner stdout intact
            spec = importlib.util.spec_from_file_location("_test_worker_mod", str(HERE / "worker.py"))
            mod = importlib.util.module_from_spec(spec)
            spec.loader.exec_module(mod)
            cls.worker = mod
        finally:
            os.dup2 = orig_dup2
            sys.stdout = orig_stdout
            sys.argv = orig_argv

    def _make_stub_identifier(self, ls_probs, feat_vec, enable_immature=True):
        import torch

        ident = self.worker.Identifier.__new__(self.worker.Identifier)
        ident.np = np
        ident.torch = torch
        ident.F = torch.nn.functional
        ident.mean = np.array(self.worker.MEAN, np.float32)[:, None, None]
        ident.std = np.array(self.worker.STD, np.float32)[:, None, None]
        ident.fusion = False
        ident.fusion_backend = "legacy"
        ident.head_id = "head_test"
        ident.old_to_new = None
        ident.leaves = ["Mechanitis polymnia", "Greta oto"]
        ident.sp_vocab = ["Mechanitis polymnia", "Greta oto"]
        ident.sp_index = {n: i for i, n in enumerate(ident.sp_vocab)}
        ident.ge_vocab = ["Mechanitis", "Greta"]
        ident.ge_index = {n: i for i, n in enumerate(ident.ge_vocab)}
        ident.leaf2sp = np.array([0, 1], dtype=np.int64)
        ident.leaf2ge = np.array([0, 1], dtype=np.int64)
        ident.is_ssp = np.array([False, False], dtype=bool)
        ident.higher = None
        ident.geo = None
        ident.beta_display_cal = None
        ident.field_sex = None

        class StubV6:
            def crop(self, raw, **kwargs):
                return Image.new("RGB", (224, 224), (100, 120, 140)), {
                    "geometry": {"status": "success"},
                    "wing_box": [0.1, 0.1, 0.9, 0.9],
                    "boxes": [],
                }

        class StubEncoder:
            def __init__(self, vec):
                self.vec = np.asarray(vec, dtype=np.float32)[None, :]
                self.calls = 0

            def run(self, _out, _feed):
                self.calls += 1
                return [self.vec.copy()]

        class StubHead:
            def __call__(self, _x):
                return torch.tensor([[3.0, 0.5]], dtype=torch.float32)

        import lifestage as ls_mod

        class StubLifeStage(ls_mod.LifeStagePredictor):
            def __init__(self):
                self.version = "lifestage-cs6t-20261014"
                self.threshold = 0.51

            def probs(self, _feat):
                return torch.tensor([ls_probs], dtype=torch.float32)

        ident.v6 = StubV6()
        ident.encoder = StubEncoder(feat_vec)
        ident.head = StubHead()
        ident.life_stage = StubLifeStage()
        ident._immature_mod = imm_mod
        ident.immature_id = imm_mod.ImmatureIdentifier(STAGE_DIR, verify_sha=True) if enable_immature else None
        return ident

    def _write_test_jpeg(self, tmpdir):
        p = Path(tmpdir) / "test.jpg"
        Image.new("RGB", (320, 240), (40, 150, 60)).save(p, format="JPEG")
        return str(p)

    def test_adult_larva_pupa_egg_label_and_kill_switch(self):
        item0 = self.golden["items"][0]  # larva -> species
        item6 = self.golden["items"][6]  # pupa -> genus
        item15 = self.golden["items"][15]  # larva -> abstain
        with tempfile.TemporaryDirectory() as tmp:
            jpg = self._write_test_jpeg(tmp)

            # 1. Adult: 0 extra BioCLIP passes, immature_id is None, adult output identical with/without immature_id
            adult_on = self._make_stub_identifier([0.97, 0.01, 0.005, 0.005, 0.005, 0.005], item0["feat"], enable_immature=True)
            res_on = adult_on.identify(jpg)
            self.assertEqual(adult_on.encoder.calls, 1)
            self.assertIsNone(res_on["immature_id"])

            adult_off = self._make_stub_identifier([0.97, 0.01, 0.005, 0.005, 0.005, 0.005], item0["feat"], enable_immature=False)
            res_off = adult_off.identify(jpg)
            self.assertEqual(adult_off.encoder.calls, 1)
            self.assertIsNone(res_off["immature_id"])
            for k in ("species", "subspecies", "genus", "top", "crop", "wingBox", "prior", "head"):
                self.assertEqual(res_on[k], res_off[k])

            # 2. Larva triggered (identify + predict_raw): 2 BioCLIP calls (1 adult + 1 center-70%)
            larva_id = self._make_stub_identifier([0.02, 0.94, 0.02, 0.01, 0.005, 0.005], item0["feat"])
            res_larva = larva_id.identify(jpg)
            self.assertEqual(larva_id.encoder.calls, 2)
            self.assertTrue(res_larva["immature_id"]["triggered"])
            self.assertEqual(res_larva["immature_id"]["stage"], "larva")
            self.assertEqual(res_larva["immature_id"]["decision_rank"], "species")
            self.assertEqual(res_larva["immature_id"]["species"]["name"], item0["expected"]["species"])

            larva_raw = self._make_stub_identifier([0.02, 0.94, 0.02, 0.01, 0.005, 0.005], item0["feat"])
            raw_out = larva_raw.predict_raw(jpg)
            self.assertEqual(larva_raw.encoder.calls, 2)
            self.assertEqual(raw_out["life_stage"]["flag"], "immature")
            self.assertEqual(raw_out["immature_id"]["species"]["name"], item0["expected"]["species"])

            # 3. Pupa triggered
            pupa_id = self._make_stub_identifier([0.01, 0.04, 0.91, 0.02, 0.01, 0.01], item6["feat"])
            res_pupa = pupa_id.identify(jpg)
            self.assertEqual(pupa_id.encoder.calls, 2)
            self.assertEqual(res_pupa["immature_id"]["stage"], "pupa")
            self.assertEqual(res_pupa["immature_id"]["decision_rank"], item6["expected"]["decision_rank"])

            # 4. Abstain path
            abs_id = self._make_stub_identifier([0.01, 0.92, 0.04, 0.01, 0.01, 0.01], item15["feat"])
            res_abs = abs_id.identify(jpg)
            self.assertEqual(res_abs["immature_id"]["decision_rank"], "abstain")
            self.assertEqual(res_abs["immature_id"]["abstain_reason"], "below_family_threshold")

            # 5. Egg unsupported: 0 extra BioCLIP passes
            egg_id = self._make_stub_identifier([0.05, 0.02, 0.01, 0.90, 0.01, 0.01], item0["feat"])
            res_egg = egg_id.identify(jpg)
            self.assertEqual(egg_id.encoder.calls, 1)
            self.assertEqual(
                res_egg["immature_id"],
                {
                    "triggered": False,
                    "stage": "egg",
                    "decision_rank": "unsupported_stage",
                    "model_version": "immlep_v1_c1_s101_int8",
                    "abstain_reason": "unsupported_stage",
                },
            )

            # 6. Label/prep ignored: 0 extra BioCLIP passes
            lbl_id = self._make_stub_identifier([0.02, 0.01, 0.01, 0.01, 0.93, 0.02], item0["feat"])
            res_lbl = lbl_id.identify(jpg)
            self.assertEqual(lbl_id.encoder.calls, 1)
            self.assertIsNone(res_lbl["immature_id"])

            # 7. Runtime IMMATURE_ID=0 kill-switch: 0 extra BioCLIP passes even on larva
            prev = os.environ.get("IMMATURE_ID")
            try:
                os.environ["IMMATURE_ID"] = "0"
                killed = self._make_stub_identifier([0.01, 0.96, 0.01, 0.01, 0.005, 0.005], item0["feat"])
                res_killed = killed.identify(jpg)
                self.assertEqual(killed.encoder.calls, 1)
                self.assertIsNone(res_killed["immature_id"])
            finally:
                if prev is None:
                    os.environ.pop("IMMATURE_ID", None)
                else:
                    os.environ["IMMATURE_ID"] = prev

    def test_lifestage_predict_with_raw_single_implementation(self):
        import torch

        ident = self._make_stub_identifier([0.04, 0.89, 0.03, 0.01, 0.02, 0.01], self.golden["items"][0]["feat"])
        feat_t = torch.zeros((1, 1024), dtype=torch.float32)
        summary_a = ident.life_stage.predict(feat_t)
        summary_b, (probs_raw, not_adult_raw, threshold_raw) = ident.life_stage.predict_with_raw(feat_t)
        self.assertEqual(summary_a, summary_b)
        self.assertEqual(len(probs_raw), 6)
        self.assertAlmostEqual(not_adult_raw, 0.96, places=5)
        self.assertAlmostEqual(threshold_raw, 0.51, places=5)
        self.assertEqual(summary_b["flag"], "immature")
        worker_summary, worker_raw = ident._life_stage_detail(feat_t)
        self.assertEqual(worker_summary, summary_b)
        self.assertEqual(worker_raw, (probs_raw, threshold_raw))


if __name__ == "__main__":
    unittest.main()
