#!/usr/bin/env python3
"""Build and verify the 74-card bilingual Confirmar Field Guides browser catalog.

Reads:
  - frontend/public/identificar/confirmar/confirmar_visual_manifest.json (live 74-card manifest)
  - confirmar_74_inventory.json (override with --inventory <path>)
  - rendered_text bundle across all 9 waves (override with --rendered <path>)

Verification mode (--check) reads only the tracked manifest and catalog JSON and
requires no external WingsClassificator checkout.

Applies:
  - Verified Opus-audit text alignments where an override PNG was rendered without a separate JSON
  - Five concise field-tested card improvements (EN + ES, one field_tip home each, zero duplication):
      1. w6_01: yellow-antennae live field cue (Melinaea vs Heliconius)
      2. w7_21: honest provisional ventral guidance + consistent upperside note
      3. p01_east_napo: dorsal-view guidance + ventral yellow costal dot reminder
      4. w3b_12: West Ecuador Adelpha zina white hindwing spot caution
      5. w6_06: yellow-morph (I. s. derasa) ventral apical-dots caution

Writes:
  - frontend/public/identificar/confirmar/confirmar_guides_catalog.json

Strict fail-closed checks:
  - Exact 74 active cards matching confirmar_visual_manifest.json 1-to-1
  - Exact EN & ES parity on every card (titles, steps, regions, image assets)
  - Zero museum CAM IDs (CAM[0-9]{5,7}) anywhere in the catalog
  - Deterministic output (no wall-clock timestamp)
"""
from __future__ import annotations

import argparse
import json
import re
import sys
from collections import defaultdict
from pathlib import Path
from typing import Any

sys.dont_write_bytecode = True

REPO_ROOT = Path(__file__).resolve().parent.parent
MANIFEST_PATH = REPO_ROOT / "frontend" / "public" / "identificar" / "confirmar" / "confirmar_visual_manifest.json"
DEFAULT_OUT_PATH = REPO_ROOT / "frontend" / "public" / "identificar" / "confirmar" / "confirmar_guides_catalog.json"
DEFAULT_INVENTORY_PATH = Path(
    "/home/manuel/agent-work/WingsClassificator/reports/confirmar_pointers_broad_sex_20261215/confirmar_audit/confirmar_74_inventory.json"
)
DEFAULT_RENDERED_BUNDLE = REPO_ROOT / ".work" / "confirmar_guides_tab_20261215" / "rendered_text_src" / "all_rendered_text.json"
DEFAULT_WAVE8_TEXT_PATH = Path(
    "/home/manuel/agent-work/WingsClassificator/reports/confirmar_wave8_unified_dv_20261223/CARD_TEXT_EN_ES.json"
)
DEFAULT_TAXONOMY_PATH = REPO_ROOT / "tools" / "identifier" / "taxonomy_6fa6ab78.json"

TRIBE_TO_SUBFAMILY: dict[str, str] = {
    "Heliconiini": "Heliconiinae",
    "Brassolini": "Satyrinae",
    "Morphini": "Satyrinae",
    "Pronophilini": "Satyrinae",
    "Ithomiini": "Danainae",
    "Ageroniini": "Biblidinae",
    "Callicorini": "Biblidinae",
    "Catonephelini": "Biblidinae",
    "Nymphalini": "Nymphalinae",
    "Melitaeini": "Nymphalinae",
    "Limenitini": "Limenitidinae",
    "Preponini": "Charaxinae",
}

SUBFAMILY_TO_FAMILY: dict[str, str] = {
    "Dismorphiinae": "Pieridae",
}

SUBFAMILY_DEFAULT_TRIBE: dict[str, str] = {
    "Dismorphiinae": "Dismorphiini",
}

CAM_RE = re.compile(r"\bCAM\d{5,7}\b", re.IGNORECASE)

# Ingestion order: base waves first, then Opus-audit rendered_text overrides.
RENDERED_ORDER: list[tuple[str, str | None]] = [
    ("wave2_en", "en"), ("wave2_es", "es"),
    ("wave3a_en", "en"), ("wave3a_es", "es"),
    ("wave3b_en", "en"), ("wave3b_es", "es"),
    ("wave4_en", "en"), ("wave4_es", "es"),
    ("wave5_en", "en"), ("wave5_es", "es"),
    ("wave6_en", "en"), ("wave6_es", "es"),
    ("w7_a_en", "en"), ("w7_a_es", "es"),
    ("w7_c", None), ("w7_02", None), ("w7_03", None),
    ("w7_04_en", "en"), ("w7_04_es", "es"),
    ("w7_06", None), ("w7_10", None), ("w7_17", None), ("w7_20", None), ("w7_21", None),
    ("opus_w2_en", "en"), ("opus_w2_es", "es"),
    ("opus_w3a", None), ("opus_w4", None),
]

# Verified Opus-audit text refinements for cards whose override PNGs were rebuilt without a JSON dump.
OPUS_TEXT_PATCHES: dict[str, dict[str, Any]] = {
    "w6_06": {
        "en": {"step_titles": {1: "Same trait on underside forewing (visible when wings are closed)"}},
        "es": {"step_titles": {1: "Mismo rasgo por el reverso del ala delantera (visible con alas cerradas)"}},
    },
    "w6_07": {
        "en": {"step_a_caption": {1: "Narrow cross-bar and thin borders."}},
        "es": {"step_a_caption": {1: "Barra transversal estrecha y bordes delgados."}},
    },
    "w6_08": {
        "es": {"step_titles": {1: "Borde y cuentas blancas del reverso del ala trasera"}},
    },
    "w3b_05": {
        "en": {
            "step_caution": {1: "Supporting cue (a matter of degree): confirm with Step 1 first"},
        },
        "es": {
            "step_caution": {1: "Pista secundaria (diferencia de grado): confirme primero con el paso 1"},
        },
    },
    "w3b_08": {
        "en": {
            "note_body": (
                "Field-verified across the western slope (Chocó and coastal lowlands); "
                "reference photos include Brazilian Caligo brasiliensis and East Ecuador C. eurilochus. "
                "Rely on the hindwing ocellus ring and inner pale band."
            ),
        },
    },
    "w4_16": {
        "en": {
            "replace": [("FW", "forewing"), ("HW", "hindwing")],
        },
    },
}

# Five concise field-tested card improvements (folded cleanly into both EN and ES).
# Each lives in one home (field_tip, max 2-3 lines) with zero repetition in steps and zero CAM IDs.
PILOT_FIELD_FIXES: dict[str, dict[str, Any]] = {
    "w6_01": {
        "en": {
            "field_tip": {
                "title": "Live field cue: check antennae first",
                "body": (
                    "On live perched butterflies, antenna colour separates the genera at a glance: "
                    "Melinaea menophilus has long bright yellow to pale yellowish-white antennae, "
                    "whereas Heliconius numata has black antennae. Use wing shape and underside base (Steps 1–2) when antennae are hidden."
                ),
            },
        },
        "es": {
            "field_tip": {
                "title": "Rasgo en vivo: revise primero las antenas",
                "body": (
                    "En mariposas vivas posadas, el color de las antenas separa ambos géneros de inmediato: "
                    "Melinaea menophilus tiene antenas largas amarillas (de amarillo brillante a pálido), "
                    "mientras que Heliconius numata tiene antenas negras. Use los pasos 1–2 si las antenas quedan ocultas."
                ),
            },
        },
    },
    "w7_21": {
        "en": {
            "replace_note": {
                "title": "Upperside priority",
                "body": (
                    "The upperside forewing cream dot row is the main reliable cue; "
                    "if the forewing is worn, check the hindwing border teeth."
                ),
            },
            "field_tip": {
                "title": "Closed-wing underside photos (provisional)",
                "body": (
                    "Ignore white outer-edge dots below (both species have them). Sharp inward-pointing black hindwing border teeth "
                    "are a provisional underside clue for M. polymnia, not yet validated — confirm from the upperside or leave closed-wing shots open."
                ),
            },
        },
        "es": {
            "replace_note": {
                "title": "Prioridad en la cara superior",
                "body": (
                    "La fila de puntos crema en la cara superior del ala anterior es la pista más fiable; "
                    "si el ala está gastada, revise los dientes del ala posterior."
                ),
            },
            "field_tip": {
                "title": "Fotos ventrales con alas cerradas (provisional)",
                "body": (
                    "Ignore los puntos blancos del borde por debajo (ambas los tienen). Los dientes negros agudos en el borde del ala posterior "
                    "son una pista ventral provisional para M. polymnia, aún sin validar: confirme por la cara superior o deje abierta la identificación."
                ),
            },
        },
    },
    "p01_east_napo": {
        "en": {
            "field_tip": {
                "title": "Open-wing dorsal photos",
                "body": (
                    "Use Step 2 (hindwing base) only as support: if Step 1 on the underside is hidden on a dorsal-only photo, "
                    "leave the ID open."
                ),
            },
        },
        "es": {
            "field_tip": {
                "title": "Fotos dorsales con alas abiertas",
                "body": (
                    "Use el paso 2 (base del ala trasera) solo como apoyo: si el paso 1 del reverso queda oculto en una foto solo dorsal, "
                    "deje la identificación abierta."
                ),
            },
        },
    },
    "w3b_12": {
        "en": {
            "step_caution": {
                0: "In West Ecuador, A. zina also keeps a white hindwing spot; confirm from the underside (Step 2)",
            },
            "replace_note": {
                "title": "East vs. West Ecuador",
                "body": (
                    "On the eastern slope, a plain brown hindwing lacking any white spot immediately marks A. zina. "
                    "On the western slope, local A. zina keeps a white hindwing spot too; rely on the silvery-banded underside (Step 2)."
                ),
            },
            "field_tip": {
                "title": "West Ecuador dorsal caution",
                "body": (
                    "The dorsal plate shows an eastern A. zina without a white hindwing spot, and in West Ecuador the forewing "
                    "orange band is not enough on its own — confirm from the underside (Step 2) or leave dorsal-only West photos open."
                ),
            },
        },
        "es": {
            "step_caution": {
                0: "En el Occidente, A. zina también conserva mancha blanca; confirme con el reverso (paso 2)",
            },
            "replace_note": {
                "title": "Oriente frente a Occidente",
                "body": (
                    "En el Oriente, un ala posterior café sin mancha blanca identifica de inmediato a A. zina. "
                    "En el Occidente, A. zina también conserva una mancha blanca: guíese por el reverso muy bandeado (paso 2)."
                ),
            },
            "field_tip": {
                "title": "Cautela dorsal en el Occidente",
                "body": (
                    "La lámina dorsal muestra una A. zina del Oriente sin mancha blanca, y en el Occidente la banda naranja anterior "
                    "no basta por sí sola: confirme con el reverso (paso 2) o deje abiertas las fotos solo dorsales."
                ),
            },
        },
    },
    "w6_06": {
        "en": {
            "replace_note": {
                "title": "Two colour morphs",
                "body": (
                    "Ithomia salapia occurs in both smoky and yellow-windowed forms in East Ecuador; "
                    "judge by the lower-outer corner rather than overall wing tint."
                ),
            },
            "field_tip": {
                "title": "Yellow-morph underside caution (I. salapia derasa)",
                "body": (
                    "The underside plate shows only the smoky morph (I. s. salapia). "
                    "Yellow-windowed I. s. derasa can also show bright rust-orange margins and crisp white apical dots like N. inachia, "
                    "so do not separate them by apical dots alone."
                ),
            },
        },
        "es": {
            "replace_note": {
                "title": "Dos formas de color",
                "body": (
                    "Ithomia salapia se presenta en formas ahumadas y de ventanas amarillas en el Oriente; "
                    "guíese por el ángulo inferior externo más que por el tono general del ala."
                ),
            },
            "field_tip": {
                "title": "Cautela en el reverso de la forma amarilla (I. salapia derasa)",
                "body": (
                    "La lámina ventral muestra solo la forma ahumada (I. s. salapia). "
                    "La forma amarilla (I. s. derasa) también puede mostrar bordes óxido vivos y puntos blancos apicales como N. inachia, "
                    "así que no las separe solo por los puntos apicales."
                ),
            },
        },
    },
}


def load_rendered_map(bundle_path: Path) -> dict[str, dict[str, list[dict[str, Any]]]]:
    raw = json.loads(bundle_path.read_text(encoding="utf-8"))
    by_card: dict[str, dict[str, list[dict[str, Any]]]] = defaultdict(dict)
    for src_key, lang_hint in RENDERED_ORDER:
        if src_key not in raw:
            continue
        data = raw[src_key]
        cards = data.get("cards", data) if isinstance(data, dict) else {}
        if not isinstance(cards, dict):
            continue
        for ck, items in cards.items():
            if ck.endswith("_en"):
                cid, lang = ck[:-3], "en"
            elif ck.endswith("_es"):
                cid, lang = ck[:-3], "es"
            elif lang_hint:
                cid, lang = ck, lang_hint
            else:
                continue
            if isinstance(items, list):
                by_card[cid][lang] = items
    return by_card


def clean_text(text: str) -> str:
    return " ".join(str(text).split()).strip()


def parse_rendered_items(items: list[dict[str, Any]]) -> dict[str, Any]:
    """Parse flat rendered_text items into structured wingspans, steps, subtitle, and field note."""
    subtitle = ""
    wingspans: list[str] = []
    note_title = ""
    note_body = ""
    steps: list[dict[str, Any]] = []

    current: dict[str, Any] | None = None
    for it in items:
        role = str(it.get("role", ""))
        text = clean_text(it.get("text", ""))
        if not text:
            continue
        if role == "subtitle" and not subtitle:
            subtitle = text
        elif role == "wingspan":
            wingspans.append(text)
        elif role == "note_title":
            note_title = text
            current = None  # Trailing image-slot view_tags after note/footer do not belong to the last step.
        elif role == "note_body":
            note_body = text
            current = None
        elif role == "footer":
            current = None
        elif role == "step_title":
            current = {
                "title": text,
                "view": None,
                "caution": None,
                "side_a": "",
                "side_b": "",
            }
            steps.append(current)
        elif current is not None:
            if role == "view_tag" and current["view"] is None:
                current["view"] = text
            elif role == "caution_badge" and current["caution"] is None:
                current["caution"] = text
            elif role == "step_caption":
                if not current["side_a"]:
                    current["side_a"] = text
                elif not current["side_b"]:
                    current["side_b"] = text

    if not steps:
        raise RuntimeError("Parsed zero diagnostic steps from rendered_text")
    for idx, st in enumerate(steps):
        if not st["side_a"] or not st["side_b"]:
            raise RuntimeError(f"Step {idx + 1} missing side_a or side_b caption: {st!r}")

    return {
        "subtitle": subtitle or None,
        "wingspan_a": wingspans[0] if len(wingspans) >= 1 else None,
        "wingspan_b": wingspans[1] if len(wingspans) >= 2 else None,
        "steps": steps,
        "field_note": {"title": note_title, "body": note_body} if note_body else None,
    }


def apply_patches(card_id: str, lang: str, parsed: dict[str, Any]) -> dict[str, Any]:
    # 1. Opus-audit text patches
    patch = OPUS_TEXT_PATCHES.get(card_id, {}).get(lang)
    if patch:
        for idx, new_title in patch.get("step_titles", {}).items():
            parsed["steps"][idx]["title"] = new_title
        for idx, new_cap in patch.get("step_a_caption", {}).items():
            parsed["steps"][idx]["side_a"] = new_cap
        for idx, new_caution in patch.get("step_caution", {}).items():
            parsed["steps"][idx]["caution"] = new_caution
        if "note_body" in patch and parsed["field_note"]:
            parsed["field_note"]["body"] = patch["note_body"]
        for old, new in patch.get("replace", []):
            for st in parsed["steps"]:
                st["title"] = st["title"].replace(old, new)
                st["side_a"] = st["side_a"].replace(old, new)
                st["side_b"] = st["side_b"].replace(old, new)
            if parsed["field_note"]:
                parsed["field_note"]["body"] = parsed["field_note"]["body"].replace(old, new)

    # 2. Field-tested improvements (one concise field_tip home per card; reconcile step caution & note)
    fix = PILOT_FIELD_FIXES.get(card_id, {}).get(lang)
    parsed["field_tip"] = None
    if fix:
        for idx, new_caution in fix.get("step_caution", {}).items():
            parsed["steps"][idx]["caution"] = new_caution
        if "replace_note" in fix:
            parsed["field_note"] = dict(fix["replace_note"])
        if "field_tip" in fix:
            parsed["field_tip"] = dict(fix["field_tip"])

    return parsed


def verify_catalog(catalog: dict[str, Any], manifest: dict[str, Any]) -> None:
    if catalog.get("schema") != "confirmar-guides-catalog/1":
        raise RuntimeError(f"Unexpected schema: {catalog.get('schema')!r}")

    # Collect all active cards from manifest
    manifest_cards: dict[str, tuple[dict[str, Any], dict[str, Any]]] = {}
    for pair in manifest["pairs"].values():
        for route in pair["routes"]:
            if route.get("status") == "active" and route.get("card_id"):
                manifest_cards[route["card_id"]] = (pair, route)

    guides = catalog.get("guides")
    if not isinstance(guides, list):
        raise RuntimeError("catalog.guides must be a list")
    if len(guides) != len(manifest_cards) or len(guides) < 74:
        raise RuntimeError(f"Catalog/manifest active card count mismatch: catalog={len(guides)} manifest={len(manifest_cards)}")
    if catalog.get("counts", {}).get("total_guides") != len(guides):
        raise RuntimeError(f"catalog.counts.total_guides mismatch: {catalog.get('counts', {}).get('total_guides')} vs {len(guides)}")

    seen: set[str] = set()
    for g in guides:
        cid = g["card_id"]
        if cid in seen:
            raise RuntimeError(f"Duplicate card_id in catalog: {cid}")
        seen.add(cid)
        if cid not in manifest_cards:
            raise RuntimeError(f"Card {cid} not active in manifest")
        _, route = manifest_cards[cid]
        for lang in ("en", "es"):
            asset = g["assets"][lang]
            m_asset = route["assets"][lang]
            for field in ("path", "width", "height", "sha256"):
                if asset.get(field) != m_asset.get(field):
                    raise RuntimeError(f"{cid}:{lang} asset.{field} mismatch: {asset.get(field)!r} vs {m_asset.get(field)!r}")
            loc = g[lang]
            if not loc.get("region") or not loc.get("steps"):
                raise RuntimeError(f"{cid}:{lang} missing region or diagnostic steps")
        if len(g["en"]["steps"]) != len(g["es"]["steps"]):
            raise RuntimeError(f"{cid} EN/ES step count mismatch: {len(g['en']['steps'])} vs {len(g['es']['steps'])}")

    if seen != set(manifest_cards.keys()):
        raise RuntimeError(f"Card ID set mismatch: diff={seen ^ set(manifest_cards.keys())}")

    # Verify all 5 pilot-10 improvements are present in EN and ES
    for cid in ("w6_01", "w7_21", "p01_east_napo", "w3b_12", "w6_06"):
        guide = next(g for g in guides if g["card_id"] == cid)
        for lang in ("en", "es"):
            if not guide[lang].get("field_tip", {}).get("body"):
                raise RuntimeError(f"Missing Pilot-10 field_tip on {cid}:{lang}")

    # Fail-closed zero CAM ID check across entire serialized JSON
    serialized = json.dumps(catalog, ensure_ascii=False)
    cam_hits = sorted(set(CAM_RE.findall(serialized)))
    if cam_hits:
        raise RuntimeError(f"CAM ID leak detected in public catalog: {cam_hits}")


def resolve_species_taxonomy(species: str, tax: dict[str, Any]) -> tuple[str, str, str]:
    """Return (family, subfamily, tribe) for a species from taxonomy_6fa6ab78.json."""
    sp_norm = " ".join(species.strip().split()[:2])
    rec = tax.get("species", {}).get(sp_norm)
    if rec is None:
        raise RuntimeError(f"Species missing from taxonomy.json: {species!r}")
    tr_idx, sf_idx = rec
    tribes = tax.get("tribes", [])
    subfams = tax.get("subfamilies", [])
    tribe = tribes[tr_idx] if isinstance(tr_idx, int) and tr_idx >= 0 else None
    subfamily = subfams[sf_idx] if isinstance(sf_idx, int) and sf_idx >= 0 else None
    if not subfamily and tribe:
        subfamily = TRIBE_TO_SUBFAMILY.get(tribe)
    if not tribe and subfamily:
        tribe = SUBFAMILY_DEFAULT_TRIBE.get(subfamily)
    if not subfamily or not tribe:
        raise RuntimeError(f"Could not resolve subfamily/tribe for {species!r} (rec={rec!r})")
    family = SUBFAMILY_TO_FAMILY.get(subfamily, "Nymphalidae")
    return family, subfamily, tribe


def resolve_pair_taxonomy(species_a: str, species_b: str, tax: dict[str, Any]) -> dict[str, str]:
    fam_a, sf_a, tr_a = resolve_species_taxonomy(species_a, tax)
    fam_b, sf_b, tr_b = resolve_species_taxonomy(species_b, tax)
    family = fam_a if fam_a == fam_b else f"{fam_a} / {fam_b}"
    subfamily = sf_a if sf_a == sf_b else f"{sf_a} / {sf_b}"
    tribe = tr_a if tr_a == tr_b else f"{tr_a} / {tr_b}"
    a_ith = tr_a == "Ithomiini"
    b_ith = tr_b == "Ithomiini"
    if a_ith and b_ith:
        scope = "ithomiini"
    elif a_ith != b_ith:
        scope = "mixed_ithomiini_non_ithomiini"
    else:
        scope = "non_ithomiini"
    return {
        "family": family,
        "subfamily": subfamily,
        "tribe": tribe,
        "subfamily_a": sf_a,
        "tribe_a": tr_a,
        "subfamily_b": sf_b,
        "tribe_b": tr_b,
        "taxonomic_scope": scope,
    }


def build_catalog(
    manifest_path: Path,
    inventory_path: Path,
    rendered_bundle_path: Path,
    wave8_text_path: Path | None = DEFAULT_WAVE8_TEXT_PATH,
    taxonomy_path: Path = DEFAULT_TAXONOMY_PATH,
) -> dict[str, Any]:
    manifest = json.loads(manifest_path.read_text(encoding="utf-8"))
    inventory = json.loads(inventory_path.read_text(encoding="utf-8"))
    rendered = load_rendered_map(rendered_bundle_path)
    if wave8_text_path and wave8_text_path.is_file():
        w8_raw = json.loads(wave8_text_path.read_text(encoding="utf-8"))
        w8_cards = w8_raw.get("cards", w8_raw) if isinstance(w8_raw, dict) else {}
        for ck, items in w8_cards.items():
            if not isinstance(items, list):
                continue
            if ck.endswith("_en"):
                rendered[ck[:-3]]["en"] = items
            elif ck.endswith("_es"):
                rendered[ck[:-3]]["es"] = items
    taxonomy = json.loads(taxonomy_path.read_text(encoding="utf-8")) if taxonomy_path.is_file() else {}

    inv_by_card = {c["card_id"]: c for c in inventory["cards"]}

    # Collect active routes by pair_id so sibling regional cards link to each other (e.g. p01_west <-> p01_east_napo)
    pair_active_cards: dict[str, list[str]] = defaultdict(list)
    active_entries: list[tuple[dict[str, Any], dict[str, Any]]] = []
    for pair in manifest["pairs"].values():
        for route in pair["routes"]:
            if route.get("status") == "active" and route.get("card_id"):
                pair_active_cards[pair["pair_id"]].append(route["card_id"])
                active_entries.append((pair, route))

    guides: list[dict[str, Any]] = []
    for pair, route in active_entries:
        cid = route["card_id"]
        inv_row = inv_by_card.get(cid)
        if inv_row is None:
            inv_row = resolve_pair_taxonomy(pair["species_a"], pair["species_b"], taxonomy)
        en_parsed = apply_patches(cid, "en", parse_rendered_items(rendered[cid]["en"]))
        es_parsed = apply_patches(cid, "es", parse_rendered_items(rendered[cid]["es"]))

        genus_a = pair["species_a"].split()[0]
        genus_b = pair["species_b"].split()[0]
        genera = [genus_a] if genus_a == genus_b else [genus_a, genus_b]

        is_cross_subfamily = inv_row["taxonomic_scope"] == "mixed_ithomiini_non_ithomiini"
        if is_cross_subfamily:
            if "Dismorphiinae" in (inv_row["subfamily_a"], inv_row["subfamily_b"]):
                group_key = "cross-subfamily:dismorphiinae-ithomiini"
                group_en = "Cross-family mimicry · Dismorphiinae × Ithomiini"
                group_es = "Mimetismo entre familias · Dismorphiinae × Ithomiini"
            else:
                group_key = "cross-subfamily:heliconiini-ithomiini"
                group_en = "Cross-subfamily mimicry · Heliconiini × Ithomiini"
                group_es = "Mimetismo entre subfamilias · Heliconiini × Ithomiini"
        else:
            group_key = f"{inv_row['subfamily'].lower()}:{inv_row['tribe'].lower()}"
            group_en = f"{inv_row['subfamily']} · {inv_row['tribe']}"
            group_es = f"{inv_row['subfamily']} · {inv_row['tribe']}"

        aliases_a = sorted({a for a in route.get("subspecies_a_aliases", []) if a})
        aliases_b = sorted({b for b in route.get("subspecies_b_aliases", []) if b})

        siblings = [other for other in pair_active_cards[pair["pair_id"]] if other != cid]

        guide = {
            "card_id": cid,
            "pair_id": pair["pair_id"],
            "species_a": pair["species_a"],
            "species_b": pair["species_b"],
            "taxon_a": route["taxon_a"],
            "taxon_b": route["taxon_b"],
            "genera": genera,
            "family": inv_row["family"],
            "subfamily": inv_row["subfamily"],
            "tribe": inv_row["tribe"],
            "subfamily_a": inv_row["subfamily_a"],
            "tribe_a": inv_row["tribe_a"],
            "subfamily_b": inv_row["subfamily_b"],
            "tribe_b": inv_row["tribe_b"],
            "taxonomic_scope": inv_row["taxonomic_scope"],
            "group_key": group_key,
            "group_en": group_en,
            "group_es": group_es,
            "side_andes": list(route["side_andes"]),
            "region_bucket": route["region_bucket"],
            "subspecies_aliases": sorted({*aliases_a, *aliases_b}),
            "sibling_card_ids": siblings,
            "assets": {
                lang: {
                    "path": route["assets"][lang]["path"],
                    "width": route["assets"][lang]["width"],
                    "height": route["assets"][lang]["height"],
                    "sha256": route["assets"][lang]["sha256"],
                }
                for lang in ("en", "es")
            },
            "en": {
                "region": route["region_en"],
                "region_detail": route.get("region_detail_en") or None,
                "view_badge": route.get("view_badge_en") or None,
                "subtitle": en_parsed["subtitle"],
                "wingspan_a": en_parsed["wingspan_a"],
                "wingspan_b": en_parsed["wingspan_b"],
                "steps": en_parsed["steps"],
                "field_note": en_parsed["field_note"],
                "field_tip": en_parsed["field_tip"],
            },
            "es": {
                "region": route["region_es"],
                "region_detail": route.get("region_detail_es") or None,
                "view_badge": route.get("view_badge_es") or None,
                "subtitle": es_parsed["subtitle"],
                "wingspan_a": es_parsed["wingspan_a"],
                "wingspan_b": es_parsed["wingspan_b"],
                "steps": es_parsed["steps"],
                "field_note": es_parsed["field_note"],
                "field_tip": es_parsed["field_tip"],
            },
        }
        guides.append(guide)

    # Deterministic taxonomic sort: Danainae:Ithomiini first, Heliconiinae next, then alphabetical, then taxon_a/b/card_id
    def sort_key(g: dict[str, Any]) -> tuple[int, str, str, str, str]:
        priority = 0 if g["group_key"] == "danainae:ithomiini" else (
            1 if g["group_key"] == "heliconiinae:heliconiini" else (
                2 if g["group_key"].startswith("cross-subfamily:") else 3
            )
        )
        return (priority, g["group_en"].lower(), g["taxon_a"].lower(), g["taxon_b"].lower(), g["card_id"])

    guides.sort(key=sort_key)

    catalog = {
        "schema": "confirmar-guides-catalog/1",
        "counts": {
            "total_guides": len(guides),
            "ithomiini": sum(1 for g in guides if g["taxonomic_scope"] == "ithomiini"),
            "non_ithomiini": sum(1 for g in guides if g["taxonomic_scope"] == "non_ithomiini"),
            "cross_subfamily": sum(1 for g in guides if g["taxonomic_scope"] == "mixed_ithomiini_non_ithomiini"),
        },
        "guides": guides,
    }
    verify_catalog(catalog, manifest)
    return catalog


def main() -> int:
    parser = argparse.ArgumentParser(description="Build or check the Confirmar Field Guides browser catalog.")
    parser.add_argument("--check", action="store_true", help="Verify existing catalog JSON against live manifest without writing.")
    parser.add_argument("--out", type=Path, default=DEFAULT_OUT_PATH)
    parser.add_argument("--manifest", type=Path, default=MANIFEST_PATH)
    parser.add_argument("--inventory", type=Path, default=DEFAULT_INVENTORY_PATH)
    parser.add_argument("--rendered", type=Path, default=DEFAULT_RENDERED_BUNDLE)
    parser.add_argument("--wave8-text", type=Path, default=DEFAULT_WAVE8_TEXT_PATH)
    parser.add_argument("--taxonomy", type=Path, default=DEFAULT_TAXONOMY_PATH)
    args = parser.parse_args()

    manifest = json.loads(args.manifest.read_text(encoding="utf-8"))
    if args.check:
        if not args.out.is_file():
            raise SystemExit(f"Catalog missing: {args.out}")
        existing = json.loads(args.out.read_text(encoding="utf-8"))
        verify_catalog(existing, manifest)
        print(f"OK: {args.out} verified ({existing['counts']['total_guides']} guides, 0 CAM leaks)")
        return 0

    catalog = build_catalog(args.manifest, args.inventory, args.rendered, args.wave8_text, args.taxonomy)
    args.out.parent.mkdir(parents=True, exist_ok=True)
    text = json.dumps(catalog, ensure_ascii=False, indent=2) + "\n"
    args.out.write_text(text, encoding="utf-8")
    print(f"Wrote {args.out} ({len(text):,} bytes, {catalog['counts']['total_guides']} guides, 0 CAM leaks)")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
