/**
 * What the caterpillar / pupa / egg card on Identificar says (components/identify/ImmatureCard.vue), from the
 * server's or the phone's `immature_id` (lib/identifyResult.ts parseImmatureId). Pure, tested on its own.
 *
 * The card names only what cleared its cut: the highest confirmed rank is the headline, with the ranks above it as
 * its path (family, then genus), never a rank below it. The likely genera are the model's own list (at most three),
 * without the genus already named; a genus of another family carries its family. Below the family cut the card
 * names no taxon. An egg gets the stage only: the life-stage head says «egg», not which order laid it.
 * No internal fields (route score, raw scores, cuts, model version) reach the view.
 */
import type { ImmatureIdResult } from './identifyResult'

export type ImmatureCardRank = 'species' | 'genus' | 'family'

export interface ImmatureCardStep {
  rank: 'family' | 'genus'
  name: string
  italic: boolean
}

export interface ImmatureCardAlt {
  name: string
  /** The genus's family when it differs from the confirmed one (or always when only the family is confirmed and it differs). */
  family: string | null
  p: number
}

export type ImmatureCardView =
  | {
      kind: 'taxon'
      stage: 'larva' | 'pupa'
      rank: ImmatureCardRank
      name: string
      italic: boolean
      p: number
      /** The confirmed ranks above the headline, family first. */
      path: ImmatureCardStep[]
      /** 'likely': only the family is confirmed (the genera are the guesses); 'other': the genus is named above. */
      altLabel: 'likely' | 'other'
      alternatives: ImmatureCardAlt[]
    }
  | { kind: 'abstain'; stage: 'larva' | 'pupa' }
  | { kind: 'egg'; stage: 'egg' }

export function immatureCard(r: ImmatureIdResult | null | undefined): ImmatureCardView | null {
  if (!r) return null
  if (r.triggered === false) return r.stage === 'egg' ? { kind: 'egg', stage: 'egg' } : null
  if (r.stage !== 'larva' && r.stage !== 'pupa') return null
  if (r.decision_rank === 'abstain') return { kind: 'abstain', stage: r.stage }
  const rank = r.decision_rank
  if (rank !== 'species' && rank !== 'genus' && rank !== 'family') return null
  const taxon = r[rank]
  const path: ImmatureCardStep[] = []
  if (rank !== 'family') path.push({ rank: 'family', name: r.family.name, italic: false })
  if (rank === 'species') path.push({ rank: 'genus', name: r.genus.name, italic: true })
  const named = rank === 'family' ? null : r.genus.name
  const alternatives = r.top3_genera
    .filter(g => g.name !== named)
    .map(g => ({ name: g.name, family: g.family !== r.family.name ? g.family : null, p: g.prob }))
  return {
    kind: 'taxon',
    stage: r.stage,
    rank,
    name: taxon.name,
    italic: rank !== 'family',
    p: taxon.prob,
    path,
    altLabel: rank === 'family' ? 'likely' : 'other',
    alternatives,
  }
}

/**
 * What «Mis identificaciones» keeps of an immature answer (lib/identifyLog.ts `imm`): the stage and, when a rank is
 * confirmed, its taxon and calibrated score; abstain and egg keep no taxon. Only stored when there is an answer, so
 * adult entries stay as they were.
 */
export type ImmatureLogSummary =
  | { stage: 'larva' | 'pupa'; rank: ImmatureCardRank; name: string; p: number }
  | { stage: 'larva' | 'pupa'; rank: 'abstain' }
  | { stage: 'egg'; rank: 'unsupported_stage' }

export function immatureSummary(r: ImmatureIdResult | null | undefined): ImmatureLogSummary | null {
  const v = immatureCard(r)
  if (!v) return null
  if (v.kind === 'egg') return { stage: 'egg', rank: 'unsupported_stage' }
  if (v.kind === 'abstain') return { stage: v.stage, rank: 'abstain' }
  return { stage: v.stage, rank: v.rank, name: v.name, p: v.p }
}
