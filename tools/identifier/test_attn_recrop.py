"""Unit tests for Slot 1 M3 (F3a replace fallback attention recrop, gamma = 1.0) in tools/identifier/worker.py."""

import hashlib
import io
import json
import os
import sys
import tempfile
import types
import unittest

import numpy as np
from PIL import Image

TOOLS_DIR = os.path.dirname(os.path.abspath(__file__))
if TOOLS_DIR not in sys.path:
    sys.path.insert(0, TOOLS_DIR)

# worker.py parses sys.argv at import time.
_SAVED_ARGV = list(sys.argv)
sys.argv = ["worker.py", "--dir", "/nonexistent", "--no-pin"]
import leaf_merges  # noqa: E402
import worker  # noqa: E402

sys.argv = _SAVED_ARGV


def _make_jpeg_bytes(w, h, color_fn=None):
    arr = np.zeros((h, w, 3), dtype=np.uint8)
    if color_fn is None:
        arr[:, :, 0] = 20
        arr[:, :, 1] = 160
        arr[:, :, 2] = 60
        # Bright target rectangle in upper-right quadrant
        arr[h // 8 : h // 2, w // 2 : (7 * w) // 8] = (240, 220, 40)
    else:
        arr = color_fn(w, h)
    buf = io.BytesIO()
    Image.fromarray(arr, mode="RGB").save(buf, format="JPEG", quality=95)
    return buf.getvalue()


class TestAttnRecropMath(unittest.TestCase):
    def test_kill_switch_env_parsing(self):
        self.assertTrue(worker.is_attn_recrop_enabled({}))
        self.assertTrue(worker.is_attn_recrop_enabled({"ATTN_RECROP": "1"}))
        self.assertTrue(worker.is_attn_recrop_enabled({"ATTN_RECROP": "true"}))
        self.assertTrue(worker.is_attn_recrop_enabled({"ATTN_RECROP": "ON"}))
        for val in ("0", "false", "FALSE", "off", "Off", "no", " NO "):
            self.assertFalse(worker.is_attn_recrop_enabled({"ATTN_RECROP": val}), msg=f"val={val!r}")

    def test_bbox_zero_and_nan_fallback_to_full_image(self):
        zeros = np.zeros((24, 24), dtype=np.float32)
        self.assertEqual(worker.attn_map_to_recrop_bbox(zeros, 800, 600), (0, 0, 800, 600))
        nans = np.full((24, 24), np.nan, dtype=np.float32)
        self.assertEqual(worker.attn_map_to_recrop_bbox(nans, 800, 600), (0, 0, 800, 600))

    def test_bbox_selects_peak_component_and_enforces_min_box_and_bounds(self):
        sal = np.zeros((24, 24), dtype=np.float32)
        # Main peak at (r=10, c=14) with 2x2 cluster
        sal[10:12, 14:16] = 10.0
        sal[10, 14] = 15.0
        # Disconnected secondary blob far away
        sal[2:4, 2:4] = 8.0
        # Landscape 1200 x 800
        ix0, iy0, ix1, iy1 = worker.attn_map_to_recrop_bbox(sal, 1200, 800)
        self.assertGreaterEqual(ix0, 0)
        self.assertGreaterEqual(iy0, 0)
        self.assertLessEqual(ix1, 1200)
        self.assertLessEqual(iy1, 800)
        # Min box fraction 0.35 -> width >= 420, height >= 280
        self.assertGreaterEqual(ix1 - ix0, 420)
        self.assertGreaterEqual(iy1 - iy0, 280)
        # Centered near column 14..16 (> 600) rather than column 2..4
        self.assertGreater(0.5 * (ix0 + ix1), 600)

        # Portrait 600 x 1000
        px0, py0, px1, py1 = worker.attn_map_to_recrop_bbox(sal, 600, 1000)
        self.assertGreaterEqual(px0, 0)
        self.assertGreaterEqual(py0, 0)
        self.assertLessEqual(px1, 600)
        self.assertLessEqual(py1, 1000)
        self.assertGreaterEqual(px1 - px0, int(0.35 * 600))
        self.assertGreaterEqual(py1 - py0, int(0.35 * 1000))

    def test_letterbox_square_resize_black_pad(self):
        im = Image.new("RGB", (40, 20), (200, 100, 50))
        sq = worker.letterbox_square_resize(im, size=40)
        arr = np.asarray(sq, dtype=np.uint8)
        self.assertEqual(arr.shape, (40, 40, 3))
        # Top & bottom 10px letterbox bars are black (0, 0, 0)
        self.assertEqual(tuple(arr[0, 20]), (0, 0, 0))
        self.assertEqual(tuple(arr[39, 20]), (0, 0, 0))
        # Center preserves color
        self.assertEqual(tuple(arr[20, 20]), (200, 100, 50))


class TestWorkerAttnRecropIntegration(unittest.TestCase):
    def setUp(self):
        try:
            import torch  # noqa: F401
        except ImportError:
            self.skipTest("torch not installed in this Python")

    def _build_env(self, td, include_attn=True, include_legacy=True, tamper_attn=False):
        import torch

        assets = os.path.join(td, "app", "assets")
        onnx_dir = os.path.join(td, "onnx")
        off_dir = os.path.join(td, "offline")
        os.makedirs(assets, exist_ok=True)
        os.makedirs(onnx_dir, exist_ok=True)
        os.makedirs(off_dir, exist_ok=True)

        merges = leaf_merges.load_leaf_merges(worker.LEAF_MERGES, worker.HEAD_SHA256, required=True)
        full_raw_leaves = sorted(set(merges.keys()) | (set(merges.values()) - {"Melinaea mothone messenina"}) | {"Danaus plexippus"})
        full_sp = sorted({" ".join(lf.split()[:2]) for lf in full_raw_leaves})
        sp_map = {s: i for i, s in enumerate(full_sp)}
        full_l2sp = [sp_map[" ".join(lf.split()[:2])] for lf in full_raw_leaves]
        n_full = len(full_raw_leaves)

        # Dummy legacy head (only used for merge hash compatibility)
        leg_path = os.path.join(assets, worker.HEAD_FILE)
        torch.save(
            {
                "feat_dim": 16,
                "leaves": full_raw_leaves,
                "rank_vocab": {"species": full_sp, "genus": sorted({lf.split()[0] for lf in full_raw_leaves})},
                "leaf2rank": {
                    "species": full_l2sp,
                    "genus": [0] * n_full,
                },
                "head_state_dict": {
                    "layer_norm.weight": torch.ones(16),
                    "layer_norm.bias": torch.zeros(16),
                    "weight": torch.randn(n_full, 16),
                },
            },
            leg_path,
        )
        leg_sha = worker._sha256_file(leg_path)

        tmp_merges = os.path.join(td, "leaf_merges_tmp.json")
        with open(worker.LEAF_MERGES, encoding="utf-8") as f:
            orig_doc = json.load(f)
        orig_doc["head"] = leg_sha
        with open(tmp_merges, "w", encoding="utf-8") as f:
            json.dump(orig_doc, f)

        with open(os.path.join(onnx_dir, "bioclip25h_visual_int8.onnx"), "wb") as f:
            f.write(b"fake-bio")
        w1d_path = os.path.join(td, worker.W1D_ONNX)
        with open(w1d_path, "wb") as f:
            f.write(b"fake-w1d")
        w1d_sha = worker._sha256_file(w1d_path)

        w1c_leg_path = os.path.join(td, worker.W1C_ONNX)
        w1c_leg_sha = worker.W1C_SHA256
        if include_legacy:
            with open(w1c_leg_path, "wb") as f:
                f.write(b"fake-w1c-legacy")
            w1c_leg_sha = worker._sha256_file(w1c_leg_path)

        w1c_attn_path = os.path.join(td, worker.W1C_ATTN_ONNX)
        w1c_attn_sha = worker.W1C_ATTN_SHA256
        if include_attn:
            with open(w1c_attn_path, "wb") as f:
                f.write(b"fake-w1c-attn")
            w1c_attn_sha = "0" * 64 if tamper_attn else worker._sha256_file(w1c_attn_path)

        onnx_head_path = os.path.join(td, worker.FUSION_ONNX_HEAD_FILE)
        onnx_meta_path = os.path.join(td, worker.FUSION_ONNX_META_FILE)
        with open(onnx_head_path, "wb") as f:
            f.write(b"fake-onnx-mmi-head")
        onnx_head_sha = worker._sha256_file(onnx_head_path)
        onnx_meta_doc = {
            "schema": worker.FUSION_ONNX_SCHEMA,
            "head_sha256": "0" * 64,
            "compat_live_head_sha256": leg_sha,
            "onnx_head_mmi": "head_slot1_v3_26_mmi.onnx",
            "onnx_head_mmi_sha256": onnx_head_sha,
            "rows": n_full,
            "K": 1,
            "blend_mode": "prob",
            "T_disp": 0.97,
            "branches": [
                {"name": "bio", "weight": 0.50},
                {"name": "w1c", "weight": 0.25},
                {"name": "w1d", "weight": 0.25},
            ],
            "leaves": full_raw_leaves,
            "species": full_sp,
            "leaf2sp": full_l2sp,
            "v3_11_beta_display_cal": {
                "species_slot1_frozen": {"a": 0.880640, "b": 0.979115, "c": 0.944051},
                "genus_slot1_frozen": {"a": 1.167092, "b": 1.144634, "c": 2.180142},
            },
        }
        with open(onnx_meta_path, "w", encoding="utf-8") as f:
            json.dump(onnx_meta_doc, f)
        onnx_meta_sha = worker._sha256_file(onnx_meta_path)

        return {
            "n_full": n_full,
            "leg_sha": leg_sha,
            "tmp_merges": tmp_merges,
            "w1d_sha": w1d_sha,
            "w1c_leg_sha": w1c_leg_sha,
            "w1c_attn_sha": w1c_attn_sha,
            "onnx_head_sha": onnx_head_sha,
            "onnx_meta_sha": onnx_meta_sha,
        }

    def test_worker_recrop_lifecycle_killswitch_fallback_and_sha_failclosed(self):
        with tempfile.TemporaryDirectory() as td:
            env_info = self._build_env(td, include_attn=True, include_legacy=True, tamper_attn=False)
            n_full = env_info["n_full"]
            w1c_calls = []
            bio_inputs = []
            crop_mode = {"status": "success"}

            class OutMeta:
                def __init__(self, name):
                    self.name = name

            class MockSO:
                def __init__(self):
                    self.intra_op_num_threads = None
                    self.inter_op_num_threads = None

                def add_session_config_entry(self, key, val):
                    pass

            class MockGraphOpt:
                ORT_ENABLE_ALL = 1

            class MockSession:
                def __init__(self, path, sess_options=None, providers=None):
                    self.path = path

                def get_outputs(self):
                    if "w1c_pre384_attn" in self.path:
                        return [OutMeta("pre384"), OutMeta("cls_attn_map")]
                    if "w1c_pre384_fp32" in self.path:
                        return [OutMeta("pre384")]
                    return [OutMeta("out")]

                def run(self, out_names, feed):
                    if "head_slot1_v3_26_mmi" in self.path:
                        logits = np.linspace(0.0, 1.0, n_full, dtype=np.float32)[None]
                        return [logits, logits * 0.9, logits * 1.1]
                    if "w1c" in self.path:
                        px = feed["pixel_values"]
                        w1c_calls.append({"path": os.path.basename(self.path), "out_names": out_names, "shape": tuple(px.shape)})
                        if out_names == ["cls_attn_map"]:
                            sal = np.zeros((1, 24, 24), dtype=np.float32)
                            sal[0, 4:10, 14:20] = 1.0
                            sal[0, 6, 16] = 5.0
                            return [sal]
                        return [np.ones((1, 12), dtype=np.float32)]
                    if "w1d" in self.path:
                        return [np.ones((1, 12), dtype=np.float32)]
                    px = feed["pixel_values"]
                    bio_inputs.append(px.copy())
                    return [np.full((1, 16), float(px.mean()) + 1.0, dtype=np.float32)]

            fake_ort = types.ModuleType("onnxruntime")
            fake_ort.SessionOptions = MockSO
            fake_ort.GraphOptimizationLevel = MockGraphOpt
            fake_ort.InferenceSession = MockSession

            fake_v6 = types.ModuleType("v6_feature")

            class MockV6:
                def __init__(self, *a, **k):
                    pass

                def crop(self, raw, manual_box=None, yolo=True):
                    # Distinct constant grey square so we can prove recrop replaced it on fallback!
                    sq = Image.new("RGB", (224, 224), (128, 128, 128))
                    st = (
                        "manual_bbox_square_letterbox"
                        if manual_box is not None
                        else ("user_full_image_square_letterbox" if not yolo else crop_mode["status"])
                    )
                    return sq, {"geometry": {"status": st}, "wing_box": None, "boxes": []}

            fake_v6.V6FeatureExtractor = MockV6
            fake_ultra = types.ModuleType("ultralytics")
            fake_ultra.YOLO = lambda *a, **k: object()

            saved_mods = {k: sys.modules.get(k) for k in ("onnxruntime", "v6_feature", "ultralytics")}
            saved_attrs = {
                k: getattr(worker, k)
                for k in (
                    "HEAD_SHA256",
                    "LEAF_MERGES",
                    "W1D_SHA256",
                    "W1C_SHA256",
                    "W1C_ATTN_SHA256",
                    "FUSION_ONNX_HEAD_SHA256",
                    "FUSION_ONNX_META_SHA256",
                )
            }
            saved_env = os.environ.get("ATTN_RECROP")

            photo_path = os.path.join(td, "sample.jpg")
            with open(photo_path, "wb") as f:
                f.write(_make_jpeg_bytes(640, 480))

            try:
                sys.modules["onnxruntime"] = fake_ort
                sys.modules["v6_feature"] = fake_v6
                sys.modules["ultralytics"] = fake_ultra
                worker.HEAD_SHA256 = env_info["leg_sha"]
                worker.LEAF_MERGES = env_info["tmp_merges"]
                worker.W1D_SHA256 = env_info["w1d_sha"]
                worker.W1C_SHA256 = env_info["w1c_leg_sha"]
                worker.W1C_ATTN_SHA256 = env_info["w1c_attn_sha"]
                worker.FUSION_ONNX_HEAD_SHA256 = env_info["onnx_head_sha"]
                worker.FUSION_ONNX_META_SHA256 = env_info["onnx_meta_sha"]
                os.environ.pop("ATTN_RECROP", None)

                # 1. Startup prefers w1c_pre384_attn_fp32.onnx and logs attn_recrop=on
                buf = io.StringIO()
                old_err = sys.stderr
                sys.stderr = buf
                try:
                    ident = worker.Identifier(td, "onnx/bioclip25h_visual_int8.onnx", 2)
                finally:
                    sys.stderr = old_err
                self.assertTrue(ident.w1c_has_attn)
                self.assertEqual(ident.w1c_pre384_output, ["pre384"])
                self.assertIn("attn_recrop=on", buf.getvalue())

                # Attach FieldSex recorder to check crop_status preservation
                fs_seen = []

                class FakeFieldSex:
                    def model_name(self, name):
                        return name

                    def score(self, feat, name, gate_p, crop):
                        fs_seen.append({"crop": crop, "sha": hashlib.sha256(feat.tobytes()).hexdigest()})
                        return {"species": name, "status": "no_wings", "p": 0.5, "sex": "male", "sure": False}

                ident.field_sex = FakeFieldSex()

                # 2. Normal success crop -> ZERO cls_attn_map call, only ["pre384"] at 224px!
                w1c_calls.clear()
                bio_inputs.clear()
                crop_mode["status"] = "success"
                ans_succ = ident.identify(photo_path)
                self.assertEqual(ans_succ["crop"], "success")
                self.assertFalse(ans_succ["attnRecrop"])
                self.assertEqual(len(w1c_calls), 1)
                self.assertEqual(w1c_calls[0]["out_names"], ["pre384"])
                self.assertEqual(w1c_calls[0]["shape"], (1, 3, 224, 224))
                self.assertEqual(fs_seen[-1]["crop"], "success")
                succ_bio_hash = hashlib.sha256(bio_inputs[-1].tobytes()).hexdigest()

                # 3. Fallback crop -> fires cls_attn_map at 336px THEN pre384 at 224px on recrop; preserves crop string and updates wingBox!
                w1c_calls.clear()
                bio_inputs.clear()
                crop_mode["status"] = "centre_crop_fallback"
                ans_fb = ident.identify(photo_path)
                self.assertEqual(ans_fb["crop"], "centre_crop_fallback")
                self.assertTrue(ans_fb["attnRecrop"])
                self.assertIsInstance(ans_fb["wingBox"], list)
                self.assertEqual(len(ans_fb["wingBox"]), 4)
                self.assertNotEqual(ans_fb["wingBox"], [0.05, 0.05, 0.95, 0.95])
                self.assertEqual(len(w1c_calls), 2)
                self.assertEqual(w1c_calls[0]["out_names"], ["cls_attn_map"])
                self.assertEqual(w1c_calls[0]["shape"], (1, 3, 336, 336))
                self.assertEqual(w1c_calls[1]["out_names"], ["pre384"])
                self.assertEqual(w1c_calls[1]["shape"], (1, 3, 224, 224))
                self.assertEqual(fs_seen[-1]["crop"], "centre_crop_fallback")
                # Recrop pixels differ from the constant grey fallback square!
                self.assertNotEqual(hashlib.sha256(bio_inputs[-1].tobytes()).hexdigest(), succ_bio_hash)

                # predict_raw on fallback also fires recrop, updates wing_box, and exposes attn_recrop=True
                w1c_calls.clear()
                raw_fb = ident.predict_raw(photo_path)
                self.assertEqual(raw_fb["crop_status"], "centre_crop_fallback")
                self.assertTrue(raw_fb["attn_recrop"])
                self.assertEqual(raw_fb["wing_box"], ans_fb["wingBox"])
                self.assertEqual([c["out_names"] for c in w1c_calls], [["cls_attn_map"], ["pre384"]])

                # specimen() on fallback also fires recrop via shared feature(), updates wingBox, and exposes attnRecrop
                w1c_calls.clear()
                spec_fb = ident.specimen({"photos": [{"key": "a", "path": photo_path}]}, sex_model=None)
                self.assertEqual(spec_fb["photos"]["a"]["crop"], "centre_crop_fallback")
                self.assertTrue(spec_fb["photos"]["a"]["attnRecrop"])
                self.assertEqual(spec_fb["photos"]["a"]["wingBox"], ans_fb["wingBox"])
                self.assertEqual([c["out_names"] for c in w1c_calls], [["cls_attn_map"], ["pre384"]])

                # Fail-open if _run_f3a_recrop raises: keeps detector crop & wingBox
                orig_recrop = ident._run_f3a_recrop
                try:
                    def _boom(_raw):
                        raise RuntimeError("boom")
                    ident._run_f3a_recrop = _boom
                    buf_fail = io.StringIO()
                    sys.stderr = buf_fail
                    try:
                        ans_boom = ident.identify(photo_path)
                    finally:
                        sys.stderr = old_err
                    self.assertEqual(ans_boom["crop"], "centre_crop_fallback")
                    self.assertFalse(ans_boom["attnRecrop"])
                    self.assertIsNone(ans_boom["wingBox"])
                    self.assertIn("attn recrop failed", buf_fail.getvalue())
                finally:
                    ident._run_f3a_recrop = orig_recrop

                # Explicit manual box skips recrop
                w1c_calls.clear()
                raw_box = ident.predict_raw(photo_path, box=[0.1, 0.1, 0.9, 0.9])
                self.assertFalse(raw_box["attn_recrop"])
                self.assertEqual(len(w1c_calls), 1)
                self.assertEqual(w1c_calls[0]["out_names"], ["pre384"])

                # 4. ATTN_RECROP=0 kill-switch disables recrop instantly (0 cls_attn_map calls)
                os.environ["ATTN_RECROP"] = "0"
                w1c_calls.clear()
                bio_inputs.clear()
                ans_off = ident.identify(photo_path)
                self.assertEqual(ans_off["crop"], "centre_crop_fallback")
                self.assertFalse(ans_off["attnRecrop"])
                self.assertEqual(len(w1c_calls), 1)
                self.assertEqual(w1c_calls[0]["out_names"], ["pre384"])
                self.assertEqual(hashlib.sha256(bio_inputs[-1].tobytes()).hexdigest(), succ_bio_hash)

                # Startup log reflects attn_recrop=off when ATTN_RECROP=0
                buf_off = io.StringIO()
                sys.stderr = buf_off
                try:
                    worker.Identifier(td, "onnx/bioclip25h_visual_int8.onnx", 2)
                finally:
                    sys.stderr = old_err
                self.assertIn("attn_recrop=off", buf_off.getvalue())
                os.environ.pop("ATTN_RECROP", None)

                # 5. Bad SHA-256 on w1c_pre384_attn_fp32.onnx:
                # 5a. ATTN_RECROP=0 bypasses even a bad attention file directly to legacy w1c_pre384_fp32.onnx
                worker.W1C_ATTN_SHA256 = "f" * 64
                os.environ["ATTN_RECROP"] = "0"
                buf_bypass = io.StringIO()
                sys.stderr = buf_bypass
                try:
                    ident_bypass = worker.Identifier(td, "onnx/bioclip25h_visual_int8.onnx", 2)
                finally:
                    sys.stderr = old_err
                self.assertFalse(ident_bypass.w1c_has_attn)
                self.assertIn("attn_recrop=off", buf_bypass.getvalue())
                os.environ.pop("ATTN_RECROP", None)

                # 5b. ATTN_RECROP=1 + corrupt attention file + valid legacy w1c -> logs warning and falls back to legacy!
                buf_bad = io.StringIO()
                sys.stderr = buf_bad
                try:
                    ident_bad = worker.Identifier(td, "onnx/bioclip25h_visual_int8.onnx", 2)
                finally:
                    sys.stderr = old_err
                self.assertFalse(ident_bad.w1c_has_attn)
                self.assertIn("falling back to w1c_pre384_fp32.onnx", buf_bad.getvalue())
                self.assertIn("attn_recrop=off", buf_bad.getvalue())

                # 5c. Unreadable/directory attention path with valid legacy w1c -> logs warning and falls back cleanly
                attn_p = os.path.join(td, worker.W1C_ATTN_ONNX)
                attn_bak = attn_p + ".bak"
                os.rename(attn_p, attn_bak)
                os.mkdir(attn_p)
                try:
                    buf_dir = io.StringIO()
                    sys.stderr = buf_dir
                    try:
                        ident_dir = worker.Identifier(td, "onnx/bioclip25h_visual_int8.onnx", 2)
                    finally:
                        sys.stderr = old_err
                    self.assertFalse(ident_dir.w1c_has_attn)
                    self.assertIn("unreadable", buf_dir.getvalue())
                    self.assertIn("falling back to w1c_pre384_fp32.onnx", buf_dir.getvalue())
                finally:
                    os.rmdir(attn_p)
                    os.rename(attn_bak, attn_p)

                # 5d. Corrupt attention file with NO legacy w1c present -> fails closed (ValueError)
                legacy_p = os.path.join(td, worker.W1C_ONNX)
                legacy_bak = legacy_p + ".bak"
                os.rename(legacy_p, legacy_bak)
                try:
                    with self.assertRaisesRegex(ValueError, "SHA-256 differs"):
                        worker.Identifier(td, "onnx/bioclip25h_visual_int8.onnx", 2)
                finally:
                    os.rename(legacy_bak, legacy_p)

                # 6. Clean automatic fallback to legacy w1c_pre384_fp32.onnx when w1c_pre384_attn_fp32.onnx is absent
                os.unlink(os.path.join(td, worker.W1C_ATTN_ONNX))
                worker.W1C_ATTN_SHA256 = env_info["w1c_attn_sha"]
                buf_leg = io.StringIO()
                sys.stderr = buf_leg
                try:
                    ident_leg = worker.Identifier(td, "onnx/bioclip25h_visual_int8.onnx", 2)
                finally:
                    sys.stderr = old_err
                self.assertFalse(ident_leg.w1c_has_attn)
                self.assertIn("attn_recrop=off", buf_leg.getvalue())
                w1c_calls.clear()
                ans_leg_fb = ident_leg.identify(photo_path)
                self.assertFalse(ans_leg_fb["attnRecrop"])
                self.assertEqual(len(w1c_calls), 1)
                self.assertEqual(w1c_calls[0]["path"], "w1c_pre384_fp32.onnx")
            finally:
                if saved_env is None:
                    os.environ.pop("ATTN_RECROP", None)
                else:
                    os.environ["ATTN_RECROP"] = saved_env
                for k, v in saved_attrs.items():
                    setattr(worker, k, v)
                for k, v in saved_mods.items():
                    if v is None:
                        sys.modules.pop(k, None)
                    else:
                        sys.modules[k] = v


if __name__ == "__main__":
    unittest.main()
