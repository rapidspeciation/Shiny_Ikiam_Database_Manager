<script setup lang="ts">
/**
 * The caterpillar / pupa / egg card at the top of an Identificar result (views/IdentifyView.vue), from the immature
 * model's answer (lib/immatureCard.ts). Static: nothing on it is clickable. Green outline: a confirmed taxon; amber:
 * the model names no family; blue: an egg (the stage only). The adult wing match below stays, demoted by the view.
 */
import { computed } from 'vue'
import { Info } from 'lucide-vue-next'
import type { ImmatureIdResult } from '../../lib/identifyResult'
import { immatureCard } from '../../lib/immatureCard'
import { percent } from '../../lib/identifyResult'
import { locale } from '../../lib/i18n'

const props = defineProps<{ result: ImmatureIdResult | null | undefined }>()
const card = computed(() => immatureCard(props.result))

// The stage badges by language: «Pupa» and «Huevo» already mean the bare stage elsewhere in the app.
const STAGE = {
  larva: { es: 'Oruga', en: 'Caterpillar ID' },
  pupa: { es: 'Pupa', en: 'Pupa ID' },
  egg: { es: 'Huevo', en: 'Egg' },
} as const
const stageWord = computed(() => (card.value ? STAGE[card.value.stage][locale.value === 'en' ? 'en' : 'es'] : ''))
</script>

<template>
  <section
    v-if="card"
    class="imm-card rounded-md border bg-surface"
    :class="card.kind === 'taxon' ? 'imm-taxon' : card.kind === 'abstain' ? 'imm-abstain' : 'imm-egg'"
    data-testid="immature-card"
    :data-kind="card.kind"
    :data-stage="card.stage"
    :data-rank="card.kind === 'taxon' ? card.rank : undefined"
  >
    <div class="flex flex-nowrap items-center gap-2 px-3 pt-2.5" data-testid="immature-header">
      <span class="imm-badge" data-testid="immature-stage">{{ stageWord }}</span>
      <span v-if="card.kind === 'taxon'" class="imm-pill" data-testid="immature-rank">{{
        card.rank === 'species' ? $t('Especie') : card.rank === 'genus' ? $t('Género') : $t('Familia')
      }}</span>
    </div>

    <template v-if="card.kind === 'taxon'">
      <div class="flex items-start justify-between gap-3 px-3 pt-1.5 pb-2.5">
        <div class="min-w-0">
          <p v-if="card.path.length" class="imm-path text-sm text-fg-muted" data-testid="immature-path">
            <span v-for="s in card.path" :key="s.rank" class="imm-step" :data-rank="s.rank"
              ><i v-if="s.italic">{{ s.name }}</i
              ><template v-else>{{ s.name }}</template></span
            >
          </p>
          <h2 class="text-2xl leading-tight font-semibold break-words" data-testid="immature-name">
            <i v-if="card.italic">{{ card.name }}</i
            ><template v-else>{{ card.name }}</template>
          </h2>
        </div>
        <div class="flex shrink-0 flex-col items-end pt-1">
          <p class="text-2xl leading-tight font-semibold whitespace-nowrap tabular-nums text-brand-text" data-testid="immature-p">{{ percent(card.p) }}</p>
          <span class="text-xs text-fg-subtle">{{ $t('confianza calibrada') }}</span>
        </div>
      </div>
      <div v-if="card.alternatives.length" class="border-t border-border px-3 py-2" data-testid="immature-alts">
        <p class="text-xs font-medium text-fg-muted">{{ card.altLabel === 'likely' ? $t('Géneros probables') : $t('Otros géneros') }}</p>
        <ul class="mt-1 flex flex-wrap gap-1.5">
          <li v-for="g in card.alternatives" :key="g.name" class="imm-chip" data-testid="immature-alt">
            <i class="font-medium">{{ g.name }}</i
            ><span v-if="g.family" class="text-fg-muted" data-testid="immature-alt-family">{{ ` (${g.family})` }}</span
            >{{ ' ' }}<span class="tabular-nums text-fg-muted">{{ percent(g.p) }}</span>
          </li>
        </ul>
      </div>
    </template>

    <p v-else-if="card.kind === 'abstain'" class="px-3 pt-1.5 pb-2.5 text-[0.9375rem] leading-snug" data-testid="immature-abstain">
      {{
        card.stage === 'pupa'
          ? $t('No hay confianza suficiente para asignar una familia de Lepidoptera. Puede ser un taxón poco conocido o una pupa de otro insecto.')
          : $t('No hay confianza suficiente para asignar una familia de Lepidoptera. Puede ser un taxón poco conocido o una larva de otro insecto.')
      }}
    </p>

    <p v-else class="px-3 pt-1.5 pb-2.5 text-[0.9375rem] leading-snug" data-testid="immature-egg">
      {{ $t('La identificación taxonómica no está disponible para la etapa de huevo.') }}
    </p>

    <p v-if="card.kind !== 'egg'" class="flex items-start gap-1.5 border-t border-border px-3 py-2 text-xs text-fg-muted" data-testid="immature-footer">
      <Info :size="14" class="mt-px shrink-0" aria-hidden="true" />
      <span>{{ $t('La coincidencia de alas de abajo fue entrenada con adultos y no aplica aquí.') }}</span>
    </p>
  </section>
</template>

<style scoped>
.imm-card {
  border-width: 1px;
  border-left-width: 4px;
}
.imm-taxon {
  border-color: var(--match-edge);
}
.imm-abstain {
  border-color: var(--pending-edge);
}
.imm-egg {
  border-color: var(--cell-person-edge);
}
.imm-badge,
.imm-pill {
  border: 1px solid transparent;
  border-radius: 0.25rem;
  padding: 0.0625rem 0.5rem;
  font-size: 0.75rem;
  font-weight: 600;
  line-height: 1.25rem;
  white-space: nowrap;
}
.imm-taxon .imm-badge {
  background: var(--brand-soft);
  color: var(--brand-text);
}
.imm-abstain .imm-badge {
  background: var(--cell-pending);
  color: var(--pending-text);
}
.imm-egg .imm-badge {
  background: var(--cell-person);
  color: var(--cell-person-text);
}
.imm-pill {
  border: 1px solid var(--match-edge);
  color: var(--brand-text);
  font-weight: 500;
}
.imm-step + .imm-step::before {
  content: '›';
  margin: 0 0.375rem;
  color: var(--fg-subtle);
}
.imm-chip {
  display: inline-block;
  white-space: nowrap;
  border: 1px solid var(--border-strong);
  border-radius: 0.375rem;
  background: var(--surface-sunken);
  padding: 0.125rem 0.5rem;
  font-size: 0.875rem;
  line-height: 1.375rem;
}
</style>
