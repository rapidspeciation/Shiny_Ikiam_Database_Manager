"""ImmLep-v1 immature-stage (caterpillar & pupa) identification for the AI Identifier.

Profile S sealed candidate (C1_gleaf_center, seed 101):
- Triggered ONLY when life-stage top_class in {"larva", "pupa"} AND P(larva) + P(pupa) >= 0.85.
- Zero extra BioCLIP or head passes on adults, labels, preps, eggs, or sub-threshold larva/pupa.
- Center-70% crop on EXIF-oriented RGB image -> square grey-(128,128,128) letterbox -> 224x224 BICUBIC
  -> BioCLIP 2.5-H INT8 -> L2-normalize -> head_immature_c1_s101_int8.onnx -> coherent top-down decode
  -> Smooth Beta 3-DoF calibration + top-down monotonicity clamp -> cascade cutoffs (0.90 / 0.85 / 0.85).
- Fail-closed SHA-256 verification on startup; kill-switch env var IMMATURE_ID in {0, false, off, no}
  always returns None and skips loading/running the immature head.
"""

from __future__ import annotations

import hashlib
import io
import json
import math
import os
import sys
from pathlib import Path

import numpy as np

IMMATURE_MODEL_VERSION = "immlep_v1_c1_s101_int8"
TAU_ROUTE_STAR = 0.85
BIOCLIP_MEAN = (0.48145466, 0.4578275, 0.40821073)
BIOCLIP_STD = (0.26862954, 0.26130258, 0.27577711)
LIFESTAGE_CLASSES = ("adult", "larva", "pupa", "egg", "label", "prep")
KILL_SWITCH_OFF = frozenset({"0", "false", "off", "no"})

IMMATURE_FILES = {
    "head_immature_c1_s101_int8.onnx": {
        "bytes": 885688,
        "sha256": "bb5dccb1ad7175aadb74f0f3204eb42ab0eddded94e665b23ce2c05fa4be4b22",
    },
    "w2_hierarchy_meta.json": {
        "bytes": 29305,
        "sha256": "43f3b20f87eb3d58094ed5eb132519eb1db86aa80c8c9ebae73abc2476029f36",
    },
    "w2_calibrator_frozen.json": {
        "bytes": 914,
        "sha256": "caef746355d62ea93133fdacb91c3424b09fa934a816d324c584e367f19e44c6",
    },
    "immature_taxonomy_names.json": {
        "bytes": 29697,
        "sha256": "7eaec1b6922c9bf3e95e8991962e2353d3057b2d28262483f039528a1f7dcb32",
    },
}

_MEAN_ARR = np.array(BIOCLIP_MEAN, dtype=np.float32).reshape(1, 3, 1, 1)
_STD_ARR = np.array(BIOCLIP_STD, dtype=np.float32).reshape(1, 3, 1, 1)


def is_immature_id_enabled(env=None) -> bool:
    """Return False when IMMATURE_ID kill-switch env var is '0', 'false', 'off', or 'no' (case-insensitive)."""
    src = os.environ if env is None else env
    raw = src.get("IMMATURE_ID")
    if raw is None:
        return True
    return str(raw).strip().lower() not in KILL_SWITCH_OFF


def _sha256_file(path: Path) -> str:
    h = hashlib.sha256()
    with path.open("rb") as f:
        for chunk in iter(lambda: f.read(1 << 20), b""):
            h.update(chunk)
    return h.hexdigest()


def _to_rgb_black_bg(im):
    """Convert a PIL Image to RGB, compositing any alpha/transparency onto black (0, 0, 0) for 3-way browser parity."""
    from PIL import Image

    if im.mode == "RGB" and "transparency" not in im.info:
        return im
    has_alpha = im.mode in ("RGBA", "LA", "PA", "RGBa", "La") or "transparency" in im.info
    if has_alpha:
        bg = Image.new("RGBA", im.size, (0, 0, 0, 255))
        return Image.alpha_composite(bg, im.convert("RGBA")).convert("RGB")
    return im.convert("RGB")


def open_exif_rgb(raw_bytes: bytes):
    """Decode raw image bytes into an EXIF-oriented RGB PIL Image (alpha composited on black 0)."""
    from PIL import Image, ImageOps

    with Image.open(io.BytesIO(raw_bytes)) as im:
        return _to_rgb_black_bg(ImageOps.exif_transpose(im))


def crop_center70_tensor(pil_rgb) -> np.ndarray:
    """Center-70% crop -> grey-(128,128,128) square letterbox -> 224x224 BICUBIC -> BioCLIP NCHW float32."""
    from PIL import Image

    pil_rgb = _to_rgb_black_bg(pil_rgb)
    w, h = pil_rgb.size
    cw = max(1, round(w * 0.70))
    ch = max(1, round(h * 0.70))
    x0 = (w - cw) // 2
    y0 = (h - ch) // 2
    sub = pil_rgb.crop((x0, y0, x0 + cw, y0 + ch))
    sw, sh = sub.size
    side = max(sw, sh)
    canvas = Image.new("RGB", (side, side), (128, 128, 128))
    canvas.paste(sub, ((side - sw) // 2, (side - sh) // 2))
    im224 = canvas.resize((224, 224), Image.Resampling.BICUBIC)
    arr = np.asarray(im224, dtype=np.float32).transpose(2, 0, 1)[None, ...] / 255.0
    return np.ascontiguousarray((arr - _MEAN_ARR) / _STD_ARR, dtype=np.float32)


def eval_smooth_beta(p: float, params: dict) -> float:
    """Smooth Beta 3-DoF calibration (strictly monotonic for a, b > 0)."""
    pc = min(max(float(p), 1e-6), 1.0 - 1e-6)
    z = float(params["a"]) * math.log(pc) - float(params["b"]) * math.log(1.0 - pc) + float(params["c"])
    z = min(max(z, -40.0), 40.0)
    return 1.0 / (1.0 + math.exp(-z))


def _coerce_lifestage_probs(probs) -> list[float]:
    if isinstance(probs, dict):
        return [float(probs[c]) for c in LIFESTAGE_CLASSES]
    vals = [float(v) for v in probs]
    if len(vals) != len(LIFESTAGE_CLASSES):
        raise ValueError(f"Expected {len(LIFESTAGE_CLASSES)} life-stage probabilities, got {len(vals)}")
    return vals


def route_life_stage(probs, not_adult_threshold: float, tau_route: float = TAU_ROUTE_STAR) -> dict:
    """Exact ImmLep-v1 routing decision on unrounded 6-class life-stage probabilities.

    Returns:
      - {"action": "run", "stage": "larva" | "pupa", "route_score": float}
      - {"action": "unsupported_egg", "result": {...}}
      - {"action": "skip", "result": None}
    """
    vals = _coerce_lifestage_probs(probs)
    top_idx = 0
    for i in range(1, len(vals)):
        if vals[i] > vals[top_idx]:
            top_idx = i
    top_class = LIFESTAGE_CLASSES[top_idx]
    route_score = vals[1] + vals[2]  # P(larva) + P(pupa)
    not_adult = 1.0 - vals[0]

    if top_class in ("larva", "pupa") and route_score >= float(tau_route):
        return {"action": "run", "stage": top_class, "route_score": route_score}
    if top_class == "egg" and not_adult >= float(not_adult_threshold):
        return {
            "action": "unsupported_egg",
            "result": {
                "triggered": False,
                "stage": "egg",
                "decision_rank": "unsupported_stage",
                "model_version": IMMATURE_MODEL_VERSION,
                "abstain_reason": "unsupported_stage",
            },
        }
    return {"action": "skip", "result": None}


class ImmatureIdentifier:
    """Sealed ImmLep-v1 (C1_gleaf_center s101 INT8) head + coherent decode + Smooth Beta + cascade."""

    def __init__(self, bundle_dir, ort_module=None, sess_options=None, verify_sha: bool = True):
        bundle_path = Path(bundle_dir)
        if not bundle_path.is_dir():
            raise FileNotFoundError(f"Immature bundle directory not found: {bundle_path}")

        paths = {}
        for fname, spec in IMMATURE_FILES.items():
            fpath = bundle_path / fname
            if not fpath.is_file():
                raise FileNotFoundError(f"Missing immature artifact: {fname}")
            if verify_sha:
                size = fpath.stat().st_size
                if size != spec["bytes"]:
                    raise ValueError(f"{fname}: size {size} != expected {spec['bytes']}")
                got = _sha256_file(fpath)
                if got != spec["sha256"]:
                    raise ValueError(f"{fname}: SHA-256 mismatch")
            paths[fname] = fpath

        hier = json.loads(paths["w2_hierarchy_meta.json"].read_text(encoding="utf-8"))
        cal = json.loads(paths["w2_calibrator_frozen.json"].read_text(encoding="utf-8"))
        tax = json.loads(paths["immature_taxonomy_names.json"].read_text(encoding="utf-8"))

        if hier.get("schema") != "immlep_hierarchy_meta/1":
            raise ValueError(f"Unexpected hierarchy schema: {hier.get('schema')!r}")
        if cal.get("schema") != "immlep_w2_calibrator_frozen/1":
            raise ValueError(f"Unexpected calibrator schema: {cal.get('schema')!r}")
        if cal.get("winning_method") != "smooth_beta_3dof":
            raise ValueError(f"Unsupported calibrator method: {cal.get('winning_method')!r}")
        if tax.get("schema") != "immlep_taxonomy_names/1":
            raise ValueError(f"Unexpected taxonomy schema: {tax.get('schema')!r}")
        if verify_sha and tax.get("source_hierarchy_sha256") != IMMATURE_FILES["w2_hierarchy_meta.json"]["sha256"]:
            raise ValueError("immature_taxonomy_names.json source_hierarchy_sha256 mismatch")

        self.n_leaves = int(hier["n_leaves"])
        self.n_sp = int(hier["n_sp"])
        self.n_gen = int(hier["n_gen"])
        self.n_fam = int(hier["n_fam"])
        self.leaf_to_fam = np.array(hier["leaf_to_fam"], dtype=np.int64)
        self.leaf_to_gen = np.array(hier["leaf_to_gen"], dtype=np.int64)
        self.fam_to_gen = {int(k): np.array(v, dtype=np.int64) for k, v in hier["fam_to_gen_idx"].items()}
        self.gen_to_sp = {int(k): np.array(v, dtype=np.int64) for k, v in hier["gen_to_sp_idx"].items()}

        self.fam_names = list(tax["fam_names"])
        self.gen_names = list(tax["gen_names"])
        self.sp_names = list(tax["sp_names"])
        self.gen_to_fam_idx = [int(x) for x in tax["gen_to_fam_idx"]]
        if len(self.fam_names) != self.n_fam or len(self.gen_names) != self.n_gen or len(self.sp_names) != self.n_sp:
            raise ValueError("Taxonomy name counts do not match hierarchy metadata")
        if len(self.gen_to_fam_idx) != self.n_gen:
            raise ValueError("gen_to_fam_idx length mismatch")

        self.incompatible_leaves = frozenset(
            i for i in range(self.n_leaves) if self.sp_names[i].split(" ")[0] != self.gen_names[int(self.leaf_to_gen[i])]
        )
        self.incompatible_genera = frozenset(
            g
            for g in range(self.n_gen)
            if len(self.gen_to_sp[g]) > 0 and all(int(s) in self.incompatible_leaves for s in self.gen_to_sp[g])
        )

        cp = cal["calibrator_params"]
        self.cal_fam = {k: float(cp["fam"][k]) for k in ("a", "b", "c")}
        self.cal_gen = {k: float(cp["gen"][k]) for k in ("a", "b", "c")}
        self.cal_sp = {k: float(cp["sp"][k]) for k in ("a", "b", "c")}

        cut = cal["cutoffs"]
        self.tau_sp = float(cut["tau_sp"])
        self.tau_gen = float(cut["tau_gen"])
        self.tau_fam = float(cut["tau_fam"])
        self.tau_route_star = float(cal.get("tau_route_star", TAU_ROUTE_STAR))
        self.model_version = IMMATURE_MODEL_VERSION

        if ort_module is None:
            import onnxruntime as ort_module
        if sess_options is None:
            sess_options = ort_module.SessionOptions()
            sess_options.intra_op_num_threads = 1
            sess_options.inter_op_num_threads = 1
            sess_options.graph_optimization_level = ort_module.GraphOptimizationLevel.ORT_ENABLE_ALL
            if hasattr(sess_options, "add_session_config_entry"):
                sess_options.add_session_config_entry("session.intra_op.allow_spinning", "0")
        self.session = ort_module.InferenceSession(
            str(paths["head_immature_c1_s101_int8.onnx"]),
            sess_options=sess_options,
            providers=["CPUExecutionProvider"],
        )
        self.in_name = self.session.get_inputs()[0].name

    def decode_logits(self, logits, stage: str, route_score: float) -> dict:
        """Float64 softmax -> coherent top-down decode -> Smooth Beta + clamp -> cascade."""
        if stage not in ("larva", "pupa"):
            raise ValueError(f"Invalid immature stage: {stage!r}")
        arr = np.asarray(logits, dtype=np.float64)
        if arr.ndim == 2:
            arr = arr[0]
        if arr.shape != (self.n_leaves,):
            raise ValueError(f"Expected logits shape ({self.n_leaves},), got {arr.shape}")

        z = arr - np.max(arr)
        e = np.exp(z)
        probs = e / np.sum(e)

        fam_p_all = np.bincount(self.leaf_to_fam, weights=probs, minlength=self.n_fam)
        gen_p_all = np.bincount(self.leaf_to_gen, weights=probs, minlength=self.n_gen)

        f_raw = int(np.argmax(fam_p_all))
        gc_raw = self.fam_to_gen[f_raw]
        g_raw = int(gc_raw[int(np.argmax(gen_p_all[gc_raw]))])
        sc_raw = self.gen_to_sp[g_raw]
        s_raw = int(sc_raw[int(np.argmax(probs[sc_raw]))])

        # Coherent-only probability mass (zeroing out incompatible leaves without renormalizing)
        probs_coh = probs.copy()
        for bad_leaf in self.incompatible_leaves:
            probs_coh[bad_leaf] = 0.0
        fam_p_coh = np.bincount(self.leaf_to_fam, weights=probs_coh, minlength=self.n_fam)
        gen_p_coh = np.bincount(self.leaf_to_gen, weights=probs_coh, minlength=self.n_gen)

        order_g = np.argsort(-gen_p_coh, kind="stable")

        if s_raw in self.incompatible_leaves:
            decision_rank = "abstain"
            abstain_reason = "inconsistent_taxonomy"
            family_obj = None
            genus_obj = None
            species_obj = None
            top3_genera = []
            for g in order_g:
                gi = int(g)
                if gi in self.incompatible_genera:
                    continue
                rg = float(gen_p_coh[gi])
                top3_genera.append(
                    {
                        "name": self.gen_names[gi],
                        "family": self.fam_names[self.gen_to_fam_idx[gi]],
                        "prob": round(eval_smooth_beta(rg, self.cal_gen), 4),
                        "raw_prob": round(rg, 4),
                    }
                )
                if len(top3_genera) >= 3:
                    break
        else:
            # Select and score confirmed path strictly on coherent masked probabilities (no renormalization)
            f_star = int(np.argmax(fam_p_coh))
            gc = self.fam_to_gen[f_star]
            g_star = int(gc[int(np.argmax(gen_p_coh[gc]))])
            sc = self.gen_to_sp[g_star]
            s_star = int(sc[int(np.argmax(probs_coh[sc]))])

            raw_fam = float(fam_p_coh[f_star])
            raw_gen = float(gen_p_coh[g_star])
            raw_sp = float(probs_coh[s_star])

            pf = eval_smooth_beta(raw_fam, self.cal_fam)
            pg = min(eval_smooth_beta(raw_gen, self.cal_gen), pf)
            ps = min(eval_smooth_beta(raw_sp, self.cal_sp), pg)

            if ps >= self.tau_sp:
                decision_rank = "species"
                abstain_reason = None
            elif pg >= self.tau_gen:
                decision_rank = "genus"
                abstain_reason = None
            elif pf >= self.tau_fam:
                decision_rank = "family"
                abstain_reason = None
            else:
                decision_rank = "abstain"
                abstain_reason = "below_family_threshold"

            family_obj = {"name": self.fam_names[f_star], "prob": round(pf, 4), "raw_prob": round(raw_fam, 4)}
            genus_obj = {"name": self.gen_names[g_star], "prob": round(pg, 4), "raw_prob": round(raw_gen, 4)}
            species_obj = {"name": self.sp_names[s_star], "prob": round(ps, 4), "raw_prob": round(raw_sp, 4)}

            top3_genera = []
            if g_star not in self.incompatible_genera:
                top3_genera.append(
                    {
                        "name": self.gen_names[g_star],
                        "family": self.fam_names[self.gen_to_fam_idx[g_star]],
                        "prob": round(pg, 4),
                        "raw_prob": round(raw_gen, 4),
                    }
                )
            for g in order_g:
                gi = int(g)
                if gi == g_star or gi in self.incompatible_genera:
                    continue
                rg = float(gen_p_coh[gi])
                top3_genera.append(
                    {
                        "name": self.gen_names[gi],
                        "family": self.fam_names[self.gen_to_fam_idx[gi]],
                        "prob": round(eval_smooth_beta(rg, self.cal_gen), 4),
                        "raw_prob": round(rg, 4),
                    }
                )
                if len(top3_genera) >= 3:
                    break

        return {
            "triggered": True,
            "stage": stage,
            "route_score": round(float(route_score), 4),
            "decision_rank": decision_rank,
            "family": family_obj,
            "genus": genus_obj,
            "species": species_obj,
            "top3_genera": top3_genera,
            "cutoffs": {"species": self.tau_sp, "genus": self.tau_gen, "family": self.tau_fam},
            "model_version": self.model_version,
            "abstain_reason": abstain_reason,
        }

    def predict_feature(self, feat, stage: str, route_score: float) -> dict:
        """L2-normalize a 1024-D BioCLIP feature, run the INT8 head, and decode."""
        vec = np.asarray(feat, dtype=np.float32)
        if vec.ndim == 1:
            vec = vec[None, :]
        if vec.shape != (1, 1024):
            raise ValueError(f"Expected feature shape (1, 1024), got {vec.shape}")
        norm = np.linalg.norm(vec, axis=1, keepdims=True)
        vec = np.ascontiguousarray(vec / np.maximum(norm, 1e-12), dtype=np.float32)
        logits = self.session.run(None, {self.in_name: vec})[0][0].astype(np.float64)
        return self.decode_logits(logits, stage=stage, route_score=route_score)

    def predict_image(self, raw_bytes_or_pil, encode_bioclip_fn, stage: str, route_score: float) -> dict:
        """Center-70% crop -> BioCLIP encoder -> L2-norm -> ImmLep-v1 head -> decode."""
        pil_rgb = open_exif_rgb(raw_bytes_or_pil) if isinstance(raw_bytes_or_pil, (bytes, bytearray, memoryview)) else raw_bytes_or_pil
        x = crop_center70_tensor(pil_rgb)
        feat = encode_bioclip_fn(x)
        return self.predict_feature(feat, stage=stage, route_score=route_score)


def load_immature_identifier(root, ort_module=None, sess_options=None, env=None):
    """Fail-closed loader for <root>/immature_v1/. Returns None if disabled, absent, or invalid."""
    if not is_immature_id_enabled(env):
        return None
    bundle_dir = os.path.join(root, "immature_v1")
    if not os.path.isdir(bundle_dir):
        return None
    try:
        return ImmatureIdentifier(bundle_dir, ort_module=ort_module, sess_options=sess_options, verify_sha=True)
    except Exception as e:
        print(f"Immature identifier not loaded: {type(e).__name__}: {e}"[:300], file=sys.stderr)
        return None
