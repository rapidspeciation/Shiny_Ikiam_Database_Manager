/**
 * Contract-valid `immature_id` payloads (server/identify-photos.mjs immatureIdBlock) under the frozen cuts
 * species 0.90 / genus 0.85 / family 0.85, coherent top-down (species <= genus <= family, each inside its parent).
 * Used by the card's unit tests, the view's tests and the screenshot run (mocked /api/visitor/identify).
 */
export const CUTOFFS = { species: 0.9, genus: 0.85, family: 0.85 } as const
const base = { triggered: true, cutoffs: CUTOFFS, model_version: 'immlep_v1_c1_s101_int8' } as const

/** Caterpillar, species confirmed (0.93 >= 0.90). */
export const LARVA_SPECIES = {
  ...base,
  stage: 'larva',
  route_score: 0.9912,
  decision_rank: 'species',
  family: { name: 'Nymphalidae', prob: 0.9981, raw_prob: 0.9994 },
  genus: { name: 'Mechanitis', prob: 0.9642, raw_prob: 0.9811 },
  species: { name: 'Mechanitis polymnia', prob: 0.9305, raw_prob: 0.9563 },
  top3_genera: [
    { name: 'Mechanitis', family: 'Nymphalidae', prob: 0.9642, raw_prob: 0.9811 },
    { name: 'Melinaea', family: 'Nymphalidae', prob: 0.0211, raw_prob: 0.0102 },
    { name: 'Hypothyris', family: 'Nymphalidae', prob: 0.0083, raw_prob: 0.0041 },
  ],
  abstain_reason: null,
} as const

/** Caterpillar, genus confirmed (0.88 >= 0.85), species below its cut (0.71 < 0.90). */
export const LARVA_GENUS = {
  ...base,
  stage: 'larva',
  route_score: 0.9733,
  decision_rank: 'genus',
  family: { name: 'Nymphalidae', prob: 0.9902, raw_prob: 0.9951 },
  genus: { name: 'Heliconius', prob: 0.8814, raw_prob: 0.9122 },
  species: { name: 'Heliconius erato', prob: 0.7102, raw_prob: 0.7633 },
  top3_genera: [
    { name: 'Heliconius', family: 'Nymphalidae', prob: 0.8814, raw_prob: 0.9122 },
    { name: 'Eueides', family: 'Nymphalidae', prob: 0.0721, raw_prob: 0.0502 },
    { name: 'Dryas', family: 'Nymphalidae', prob: 0.0244, raw_prob: 0.0161 },
  ],
  abstain_reason: null,
} as const

/** Caterpillar, family only (0.91 >= 0.85, genus 0.46 < 0.85); one likely genus of another family. */
export const LARVA_FAMILY = {
  ...base,
  stage: 'larva',
  route_score: 0.9105,
  decision_rank: 'family',
  family: { name: 'Nymphalidae', prob: 0.9127, raw_prob: 0.9388 },
  genus: { name: 'Caligo', prob: 0.4613, raw_prob: 0.5021 },
  species: { name: 'Caligo eurilochus', prob: 0.2904, raw_prob: 0.3317 },
  top3_genera: [
    { name: 'Caligo', family: 'Nymphalidae', prob: 0.4613, raw_prob: 0.5021 },
    { name: 'Opsiphanes', family: 'Nymphalidae', prob: 0.2381, raw_prob: 0.2207 },
    { name: 'Automeris', family: 'Saturniidae', prob: 0.0512, raw_prob: 0.0377 },
  ],
  abstain_reason: null,
} as const

/** Caterpillar, abstain (family 0.62 < 0.85). */
export const LARVA_ABSTAIN = {
  ...base,
  stage: 'larva',
  route_score: 0.8711,
  decision_rank: 'abstain',
  family: { name: 'Erebidae', prob: 0.6203, raw_prob: 0.5844 },
  genus: { name: 'Hypercompe', prob: 0.2117, raw_prob: 0.1902 },
  species: { name: 'Hypercompe icasia', prob: 0.0934, raw_prob: 0.0811 },
  top3_genera: [
    { name: 'Hypercompe', family: 'Erebidae', prob: 0.2117, raw_prob: 0.1902 },
    { name: 'Automeris', family: 'Saturniidae', prob: 0.1404, raw_prob: 0.1288 },
    { name: 'Caligo', family: 'Nymphalidae', prob: 0.0852, raw_prob: 0.0712 },
  ],
  abstain_reason: 'below_family_threshold',
} as const

/** Pupa, genus confirmed (0.87 >= 0.85), species below its cut. */
export const PUPA_GENUS = {
  ...base,
  stage: 'pupa',
  route_score: 0.9561,
  decision_rank: 'genus',
  family: { name: 'Nymphalidae', prob: 0.9877, raw_prob: 0.9921 },
  genus: { name: 'Methona', prob: 0.8702, raw_prob: 0.8995 },
  species: { name: 'Methona confusa', prob: 0.6233, raw_prob: 0.6604 },
  top3_genera: [
    { name: 'Methona', family: 'Nymphalidae', prob: 0.8702, raw_prob: 0.8995 },
    { name: 'Thyridia', family: 'Nymphalidae', prob: 0.0611, raw_prob: 0.0455 },
    { name: 'Mechanitis', family: 'Nymphalidae', prob: 0.0302, raw_prob: 0.0207 },
  ],
  abstain_reason: null,
} as const

/** Egg: stage only. */
export const EGG = { triggered: false, stage: 'egg', decision_rank: 'unsupported_stage', model_version: 'immlep_v1_c1_s101_int8', abstain_reason: 'unsupported_stage' } as const

export const IMMATURE_FIXTURES = { LARVA_SPECIES, LARVA_GENUS, LARVA_FAMILY, LARVA_ABSTAIN, PUPA_GENUS, EGG } as const

/** Words the page must never show: internal fields, the model's name, raw scores. */
export const INTERNAL = ['route_score', 'raw_prob', 'tau', 'ImmLep', 'immlep', 'model_version', 'cutoffs', 'decision_rank', 'abstain_reason', '0.9994', '0.9563']
