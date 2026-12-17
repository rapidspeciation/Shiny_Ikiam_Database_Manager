"""Three-branch adult classification. All scores are per request, never session state."""
import hashlib
import json
import os
from pathlib import Path

MANIFEST = "3m_s1701_manifest.json"
SHA256 = "c2c985e9e994e164b3f1041d789285698c770edbce56efbb3c25802b41a43f41"
HEAD = "3m_bio_d2s_d2l_eq_s1701"
REVISION = "3m-fp32-s1701-20261217"
METHOD = "smooth_beta_3m_s1701"
NAME = "BioCLIP 2.5-H + DINOv2-S/14 + DINOv2-L/14-reg4 LoRA"
BETA = (0.629160, 1.026281, 1.305153)
# There was no separate genus fit for 3m. Return the genus probability unchanged.
CALIBRATION = (BETA, (1.0, 1.0, 0.0))


def enabled(root):
    # Keep older installations without the new asset directory usable.
    default = "3m_fp32" if (Path(root) / "server_3m").exists() else "m3_legacy"
    mode = os.environ.get("SERVER_CLS_MODE", default)
    if mode not in ("3m_fp32", "m3_legacy"):
        raise ValueError("Invalid SERVER_CLS_MODE")
    return mode == "3m_fp32"


def verify(path, expected):
    digest = hashlib.sha256()
    with open(path, "rb") as f:
        for block in iter(lambda: f.read(4 << 20), b""):
            digest.update(block)
    if digest.hexdigest() != expected:
        raise ValueError(f"{path.name} SHA-256 mismatch")


class ThreeModel:
    def __init__(self, root, session, options, head_options, space, merges):
        import numpy as np

        folder = Path(root) / "server_3m"
        verify(folder / MANIFEST, SHA256)
        spec = json.loads((folder / MANIFEST).read_text(encoding="utf-8"))
        if merges != spec["leaf_merges"] or len(space["leaves"]) != 15300 or len(space["sp_vocab"]) != 11959:
            raise ValueError("3m taxonomy mismatch")
        self.count_mask = np.array([spec["counts_train"][s] > 0 for s in space["sp_vocab"]])
        self.raw_species = space["leaf2sp"][space["old_to_new"]]
        self.q = spec["q"]
        self.temperatures = spec["branch_T"]

        def load(key, opts):
            entry = spec["files"][key]
            path = folder / entry["name"]
            verify(path, entry["sha256"])
            return session(str(path), opts, providers=["CPUExecutionProvider"])

        self.encoder = load("encoder", options)
        self.heads = {k: load(k, head_options) for k in spec["branch_order"]}
        self.files = spec["files"]

    def encode(self, x224):
        return self.encoder.run(["embedding"], {"pixel_values": x224})[0]

    def score(self, features):
        """Pool species before normalization. Preserve that scale for Beta and FieldSex."""
        import numpy as np

        leaves = []
        species = []
        for (key, head), temperature in zip(self.heads.items(), self.temperatures):
            logits = head.run(["logits"], {"features": features[key]})[0][0].astype(np.float64)
            p = np.exp((logits - logits.max()) / temperature)
            p /= p.sum()
            leaves.append(p)
            species.append(np.bincount(self.raw_species, weights=p, minlength=len(self.count_mask)))

        marginal = np.mean(species, axis=0)
        pool = np.mean(np.clip(species, 1e-7, 1.0) ** self.q, axis=0) ** (1 / self.q)
        pool[~self.count_mask] = 0
        # Allocate the species mass by conditional leaf frequency across the three branches.
        scale = np.divide(pool, marginal, out=np.zeros_like(pool), where=marginal > 0)
        raw = np.mean(leaves, axis=0) * scale[self.raw_species]
        if not np.isfinite(raw).all() or raw.sum() <= 0:
            raise ValueError("Invalid 3m scores")
        features["pool"] = pool
        return raw / raw.sum()
