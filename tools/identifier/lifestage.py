"""Life-stage note for the AI Identifier (release 14 Oct 2026).

A small MLP on the SAME 1024-D L2-normalised BioCLIP crop feature the identifier already computes
(no extra encoder pass): candidate `cs6t` of WingsClassificator reports/autoresearch_20261013/lifestage_seg.
Classes: adult, larva, pupa, egg, label (specimen label), prep (genitalia / dissection preparation).

The score is P(not adult) = 1 - P(adult). A photo is flagged when the score reaches the threshold
fixed on the development split (1 % of field adults flagged; 0.51). The flag never changes the
species identification; clients only show an optional note.
"""

import hashlib
from pathlib import Path

import torch
import torch.nn.functional as F

LIFESTAGE_SHA256 = "ec5b19fd8723d4cded4406f6a732c6e970ede618913c71fa876a2c23c50d07c8"
LIFESTAGE_VERSION = "lifestage-cs6t-20261014"
CLASSES = ("adult", "larva", "pupa", "egg", "label", "prep")
IMMATURE = ("larva", "pupa", "egg")
NON_HABITUS = ("label", "prep")


class LifeStagePredictor:
    def __init__(self, path):
        path = Path(path)
        if hashlib.sha256(path.read_bytes()).hexdigest() != LIFESTAGE_SHA256:
            raise ValueError("life-stage head SHA mismatch")
        ck = torch.load(path, map_location="cpu", weights_only=True)
        if ck.get("schema") != "wings-lifestage-head/1" or tuple(ck["classes"]) != CLASSES:
            raise ValueError("unexpected life-stage head schema")
        sd = ck["state_dict"]
        self.w0, self.b0 = sd["0.weight"].float(), sd["0.bias"].float()
        self.w1, self.b1 = sd["3.weight"].float(), sd["3.bias"].float()
        self.mu, self.sd = ck["mu"].float(), ck["sd"].float()
        self.temperature = float(ck["temperature"])
        self.threshold = float(ck["threshold_not_adult"])
        self.feature_dim = int(self.w0.shape[1])
        self.version = LIFESTAGE_VERSION

    @torch.no_grad()
    def probs(self, feat: torch.Tensor) -> torch.Tensor:
        """feat: (n, 1024) L2-normalised BioCLIP crop feature -> (n, 6) class probabilities."""
        z = (feat.float() - self.mu) / self.sd
        h = F.gelu(F.linear(z, self.w0, self.b0))
        return (F.linear(h, self.w1, self.b1) / self.temperature).softmax(1)

    def predict_with_raw(self, feat: torch.Tensor) -> tuple[dict, tuple[list[float], float, float]]:
        p = self.probs(feat)[0]
        probs_raw = [float(v) for v in p.tolist()]
        probs = {name: round(v, 4) for name, v in zip(CLASSES, probs_raw, strict=True)}
        not_adult_raw = float(1.0 - p[0])
        threshold_raw = float(self.threshold)
        flag = None
        if not_adult_raw >= threshold_raw:
            immature = sum(float(p[CLASSES.index(c)]) for c in IMMATURE)
            non_habitus = sum(float(p[CLASSES.index(c)]) for c in NON_HABITUS)
            flag = "label_or_preparation" if non_habitus > immature else "immature"
        summary = {
            "version": self.version,
            "probs": probs,
            "not_adult": round(not_adult_raw, 4),
            "threshold": round(threshold_raw, 4),
            "flag": flag,
        }
        return summary, (probs_raw, not_adult_raw, threshold_raw)

    def predict(self, feat: torch.Tensor) -> dict:
        summary, _ = self.predict_with_raw(feat)
        return summary
