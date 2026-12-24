<script setup lang="ts">
import { computed } from 'vue'
import { ExternalLink, FileSpreadsheet, FlaskConical } from 'lucide-vue-next'
import { useSession } from '../stores/session'
import { t } from '../lib/i18n'
import { notify } from '../lib/notice'

/**
 * Which database is open, at every width: the lab's offline copy («Copia de prueba», shortened on phones) or a link
 * to the team's Google Sheet. `surface` for a light bar (Cambios propuestos on its own page); the header is green.
 */
const props = withDefaults(defineProps<{ tone?: 'brand' | 'surface' }>(), { tone: 'brand' })
const session = useSession()
/** In Lab the header's switch (LabSwitcher.vue) already says it; the pages without a header still need this badge. */
const local = computed(() => !!session.settings?.localMode && !(session.isLab && props.tone === 'brand'))
const localMeaning = () =>
  session.isLab ? session.labMeaning() : t('Copia sin conexión: los cambios se guardan solo aquí, nunca en la hoja del equipo')
</script>

<template>
  <!--
    Outlined like the Sheet link, in neutral colours (amber means unsaved work in this app). Its meaning is on hover,
    and a tap says it at the bottom of the screen, since a phone has no hover.
  -->
  <button
    v-if="local"
    type="button"
    class="hit-target inline-flex shrink-0 items-center gap-1 rounded px-2 py-0.5 text-xs font-semibold whitespace-nowrap ring-1"
    :class="tone === 'brand' ? 'text-on-brand ring-on-brand-muted hover:bg-brand-hover' : 'text-fg ring-control hover:bg-surface-sunken'"
    :title="localMeaning()"
    :aria-label="session.isLab ? localMeaning() : `${$t('Copia de prueba')}: ${localMeaning()}`"
    :data-database="session.isLab ? 'lab' : 'local'"
    @click="notify(localMeaning(), 'info', 6000)"
  >
    <FlaskConical :size="13" aria-hidden="true" />
    <template v-if="session.isLab">Lab</template>
    <template v-else><span class="sm:hidden">{{ $t('Prueba') }}</span><span class="max-sm:hidden">{{ $t('Copia de prueba') }}</span></template>
  </button>
  <a
    v-else-if="session.settings?.sheetUrl"
    :href="session.settings.sheetUrl"
    target="_blank"
    rel="noopener"
    class="hit-target inline-flex shrink-0 items-center gap-1 rounded px-2 py-0.5 text-xs font-semibold whitespace-nowrap ring-1"
    :class="
      tone === 'brand'
        ? 'text-on-brand-muted ring-on-brand-muted/50 hover:bg-brand-hover hover:text-white'
        : 'text-brand-text ring-control hover:bg-surface-sunken'
    "
    :title="$t('Abrir Google Sheet')"
    :aria-label="$t('Abrir Google Sheet')"
    data-database="sheet"
  >
    <FileSpreadsheet :size="13" class="sm:hidden" aria-hidden="true" />
    <span class="sm:hidden">Sheet</span><span class="max-sm:hidden">Google Sheet</span>
    <ExternalLink :size="12" aria-hidden="true" />
  </a>
</template>
