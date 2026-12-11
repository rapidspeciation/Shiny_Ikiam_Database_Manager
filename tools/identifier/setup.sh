#!/bin/bash
# Puts the AI Identifier's files where the app looks for them (IDENTIFIER_DIR, by default
# shared/identifier beside the database), once, on the app server. They are taken from the
# benchmark folder made on 17 Oct 2026 (~/bioclip-bench: the venv, the crop code, the head, the
# detector and the int8 encoder) as hard links: nothing is downloaded and no space is used twice.
# Since 5 Nov 2026 the detector is the retrained nano (wing_seg_s2) at 640 px: the folder needs a v6_feature.py
# whose DETECTORS table knows its SHA-256 (added 5 Nov), wing_seg_s2.pt and its ONNX copy in app/assets, and
# Ultralytics 8.4.132 in the venv.
# The worker itself (tools/identifier/worker.py) comes with each release.
#
#   bash tools/identifier/setup.sh [dest] [source]
#   IDENTIFIER_CHECKLIST=/path/region_checklist.json   the Space's geographic prior (optional)
#   SEX_SRC=/path/sex-model   the collection sex model for the background photo readings (server/readings.mjs),
#     copied into <dest>/sex: the 19 Oct 2026 CNN (release_20261019_sexcnn cnn_strips4), a folder with model.json,
#     cand_cv/seed*_fold*.onnx (MobileNetV3-Large, 5 folds x 3 seeds, on the 4 androconial strips cut with the nano
#     wing chain's boxes: each dorsal hindwing's costal half and each ventral forewing's inner-margin half; no detector,
#     no encoder) and sex_predictions.json (its out-of-fold evidence for the supported screen, and the folds):
#     WingsClassificator reports/release_20261019_sexcnn/sex-model/. Without it the readings still give species.
#
# Then a photo is identified once to check it (about 10 s), at low priority.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
dest=${1:-/home/ubuntu/ithomiini/shared/identifier}
src=${2:-/home/ubuntu/bioclip-bench}
encoder=onnx/bioclip25h_visual_int8.onnx

for f in venv/bin/python app/v6_feature.py app/scripts/wings_v6 app/assets/head_hier_6fa6ab78.pt app/assets/wing_seg_s2.pt app/assets/wing_seg_s2.onnx app/assets/field_wingtip_override_v1.json "$encoder"; do
  test -e "$src/$f" || { echo "Missing $src/$f" >&2; exit 1; }
done
check() { [ "$(sha256sum "$1" | cut -d' ' -f1)" = "$2" ] || { echo "$1: not the expected file (SHA-256)" >&2; exit 1; }; }
check "$src/app/assets/head_hier_6fa6ab78.pt" 6fa6ab78c6c3b76566a15d322061d2a5bec95c7dd705797c75c95799e1603552
check "$src/app/assets/wing_seg_s2.pt" 65704837040293197371b4e45c7504e9e014407c32fb8c650caa0245deb71ac0
check "$src/app/assets/wing_seg_s2.onnx" 32763314aa910988a50c80569b5803075aeae5544a4cdc7e20a6524f5ea9e836
check "$src/$encoder" bf27f8e52aa74c295fb725b98fb6bd2fd467f7d4a9e1e2e7f04c610f1245cca1
# Optional Slot 1 3-backbone fusion assets (FP32 .pt fallback + Option A ONNX INT8 head +
# Apache-2.0 DINOv2-S w1c_pre384_attn_fp32.onnx / legacy w1c_pre384_fp32.onnx + Meta DINOv3-S w1d_pre384_fp32.onnx).
# Verify any present in $src before linking/copying app/assets so bad source copies never reach $dest.
fusion_pairs=(
  "app/assets/head_slot1_3bb_dist_rel_7d54b54f.pt:7d54b54f9853c9b6bd41df66138f3695190c3f47fe52880c03a031801712b6d1"
  "offline/head_slot1_v3_26_mmi.onnx:4c460b0ae0128763fe9841c331cc1185fee3047e302a2efb302fb6f5dfcb5a17"
  "offline/head_slot1_v3_26_int8.json:29da9c797eab7fe52a1c8a11140db876f42252f7e761bd7efb64e371e5b269b4"
  "onnx/w1c_pre384_attn_fp32.onnx:d6ede58be6f823cc617fddf6bea1a2b3351296fe2959f11f67438675241c7c45"
  "onnx/w1c_pre384_fp32.onnx:baddedde2f528b39f6f2a643c2630cb7f325101e9e12b4b2df66104cb1ce1366"
  "onnx/w1d_pre384_fp32.onnx:6e5174daddfca36843fcbf9db52ce593469454ffc24ae946c38c12d41358aa27"
  "app/assets/lifestage_head.pt:ec5b19fd8723d4cded4406f6a732c6e970ede618913c71fa876a2c23c50d07c8"
)
for pair in "${fusion_pairs[@]}"; do
  rel=${pair%%:*}
  want=${pair#*:}
  [ ! -f "$src/$rel" ] || check "$src/$rel" "$want"
done
grep -q V5N_WEIGHT_SHA256 "$src/app/v6_feature.py" || { echo "$src/app/v6_feature.py: not the Space's crop code of 18 Oct 2026 (no V5N)" >&2; exit 1; }
version=$("$src/venv/bin/python" -I -c 'from importlib.metadata import version; print(version("ultralytics"))')
[ "$version" = 8.4.132 ] || { echo "Ultralytics $version in $src/venv: the crop was measured with 8.4.132" >&2; exit 1; }

mkdir -p "$dest/onnx" "$dest/app" "$dest/offline"
umask 077
# Hard links (the same disk); a copy where they cannot be made.
link() { cp -al "$1" "$2" 2>/dev/null || cp -a "$1" "$2"; }
[ -e "$dest/venv" ] || link "$src/venv" "$dest/venv"
[ -e "$dest/app/v6_feature.py" ] || link "$src/app/v6_feature.py" "$dest/app/"
[ -e "$dest/app/scripts" ] || link "$src/app/scripts" "$dest/app/"
[ -e "$dest/app/assets" ] || link "$src/app/assets" "$dest/app/"
[ -e "$dest/$encoder" ] || link "$src/$encoder" "$dest/$encoder"
for pair in "${fusion_pairs[@]}"; do
  rel=${pair%%:*}
  want=${pair#*:}
  if [ -f "$src/$rel" ]; then
    [ -e "$dest/$rel" ] || link "$src/$rel" "$dest/$rel"
  fi
  if [ -f "$dest/$rel" ]; then
    check "$dest/$rel" "$want"
  fi
done
if [ -n "${IDENTIFIER_CHECKLIST:-}" ]; then cp "$IDENTIFIER_CHECKLIST" "$dest/app/assets/region_checklist.json"; fi
sha() { sha256sum "$1" | cut -d' ' -f1; }
if [ -n "${SEX_SRC:-}" ] && [ -f "$SEX_SRC/model.json" ]; then
  test -f "$SEX_SRC/sex_predictions.json" || { echo "Missing $SEX_SRC/sex_predictions.json" >&2; exit 1; }
  # the 15 networks (SHA-256 of them in name order), model.json and the evidence belong together
  nets=$(cat "$SEX_SRC"/cand_cv/seed*_fold*.onnx 2>/dev/null | sha256sum | cut -d' ' -f1)
  case "$nets:$(sha "$SEX_SRC/model.json"):$(sha "$SEX_SRC/sex_predictions.json")" in
    59463d268b3fb3bb837db11b36391a6c7c1aae890a71343abfc8e913e34e8382:ca1df44054ecbfeb581540cbc0547cc9ab6effc03c8311d2dce9cd8974c10653:dcf726d7263353c6421de7fc4097c4e488b58da5b36ebf1b78734143abd34431) echo "sex model: release_20261019_sexcnn cnn_strips4 (the 4 androconial strips, MobileNetV3, nano wing boxes)" ;;
    *) echo "$SEX_SRC: not a known sex model (networks, model.json and sex_predictions.json of the same release)" >&2; exit 1 ;;
  esac
  rm -rf "$dest/sex"
  mkdir -p "$dest/sex/cand_cv"
  cp "$SEX_SRC/model.json" "$SEX_SRC/sex_predictions.json" "$dest/sex/"
  cp "$SEX_SRC"/cand_cv/seed*_fold*.onnx "$dest/sex/cand_cv/"
elif [ -n "${SEX_SRC:-}" ]; then
  echo "$SEX_SRC: no model.json (the sex model is the 19 Oct 2026 CNN: reports/release_20261019_sexcnn/sex-model)" >&2
  exit 1
fi
find "$dest" -name __pycache__ -prune -exec rm -rf {} +
du -sh "$dest"

photo=$(ls "$src"/photos/*.jpg 2>/dev/null | head -1 || true)
if [ -n "$photo" ]; then
  scratch=$(mktemp -d)
  echo "{\"id\":\"1\",\"path\":\"$photo\",\"side\":\"East\"}" |
    YOLO_CONFIG_DIR=$scratch MPLCONFIGDIR=$scratch YOLO_OFFLINE=1 nice -n 10 "$dest/venv/bin/python" -I -B "$here/worker.py" --dir "$dest" --idle 1 2>"$scratch/err" | tail -n 1
  if [ -d "$dest/sex/cand_cv" ]; then
    # The readings' op: the photo as both views, its quarters as the four wings (its sex model answers, or says why
    # it could not).
    q='[{"box":[0.02,0.02,0.48,0.48],"kind":"forewing","half":"left","score":1},{"box":[0.52,0.02,0.98,0.48],"kind":"forewing","half":"right","score":1},{"box":[0.02,0.52,0.48,0.98],"kind":"hindwing","half":"left","score":1},{"box":[0.52,0.52,0.98,0.98],"kind":"hindwing","half":"right","score":1}]'
    echo "{\"id\":\"2\",\"op\":\"specimen\",\"photos\":[{\"key\":\"a\",\"path\":\"$photo\"}],\"side\":\"East\",\"ecuador\":true,\"sex\":{\"cam\":\"CAM000000\",\"d\":\"a\",\"v\":\"a\",\"species\":null,\"wings\":{\"d\":{\"wings\":$q,\"turnK\":0},\"v\":{\"wings\":$q,\"turnK\":0}}}}" |
      YOLO_CONFIG_DIR=$scratch MPLCONFIGDIR=$scratch YOLO_OFFLINE=1 nice -n 19 "$dest/venv/bin/python" -I -B "$here/worker.py" --dir "$dest" --threads 2 --nice 19 --idle 1 2>"$scratch/err" | tail -n 1 | cut -c1-400
  fi
  rm -rf "$scratch"
fi
