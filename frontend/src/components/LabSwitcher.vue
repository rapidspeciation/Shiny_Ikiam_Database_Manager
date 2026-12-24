<script setup lang="ts">
import { computed, ref } from 'vue'
import { FlaskConical } from 'lucide-vue-next'
import { useSession } from '../stores/session'
import { usePending } from '../stores/pending'
import { t } from '../lib/i18n'
import { errorText, notify } from '../lib/notice'

/**
 * Stable | Lab in the header: the usual app, or the staged copy at the same address (server/lab-channel.mjs). Only for
 * the people the server lets switch (its answer in /api/bootstrap), and for whoever is in Lab, to get out of it.
 */
type Channel = 'stable' | 'lab'
const NAME: Record<Channel, string> = { stable: 'Stable', lab: 'Lab' }
const session = useSession()
const pending = usePending()
const shown = computed(() => !!session.user && (session.canSwitchLab || session.isLab))
/** From the tap until the page starts again. */
const switching = ref<Channel | null>(null)
const active = computed(() => switching.value ?? session.channel)

async function go(target: Channel) {
  if (switching.value) return
  if (target === session.channel) {
    // A phone has no hover: a tap on Lab says what it is.
    if (target === 'lab') notify(session.labMeaning(), 'info', 6000)
    return
  }
  if (pending.saving) return notify(t('Se está guardando un cambio. Espera a que termine para cambiar de versión.'))
  if (
    pending.changeCount &&
    !confirm(
      t('Hay cambios sin guardar en {from}. Se conservarán en este dispositivo para cuando vuelvas a {from}. ¿Cambiar a {to}?', {
        from: NAME[session.channel],
        to: NAME[target],
      }),
    )
  )
    return
  switching.value = target
  // No automatic save on the way: it would reach the other version.
  pending.stopTimers()
  try {
    await session.switchChannel(target)
  } catch (e) {
    switching.value = null
    pending.scheduleCheck()
    pending.scheduleAutoSave()
    const down = (e as { code?: string }).code === 'LAB_UNAVAILABLE'
    notify(down ? t('Lab no responde ahora. Sigues en Stable; prueba de nuevo en un minuto.') : errorText(e), 'error')
  }
}
const SEGMENT = 'hit-target inline-flex min-h-6 items-center gap-1 rounded-sm px-1.5 focus-visible:outline-offset-1'
</script>

<template>
  <div
    v-if="shown"
    role="group"
    :aria-label="$t('Versión de la app')"
    :aria-busy="!!switching"
    class="inline-flex shrink-0 items-center rounded text-xs font-semibold whitespace-nowrap ring-1"
    :class="session.isLab ? 'ring-violet-400' : 'ring-on-brand-muted/50'"
    data-lab-switcher
  >
    <button
      type="button"
      :class="[SEGMENT, active === 'stable' ? 'bg-brand-hover text-white' : 'text-on-brand-muted hover:bg-brand-hover hover:text-white']"
      :aria-pressed="active === 'stable'"
      :title="session.isLab ? $t('Cambiar a Stable') : undefined"
      data-channel-button="stable"
      @click="go('stable')"
    >
      Stable
    </button>
    <button
      type="button"
      :class="[SEGMENT, active === 'lab' ? 'bg-fill-violet text-white' : 'text-on-brand-muted hover:bg-brand-hover hover:text-white']"
      :aria-pressed="active === 'lab'"
      :title="session.isLab ? session.labMeaning() : $t('Cambiar a Lab')"
      data-channel-button="lab"
      @click="go('lab')"
    >
      <FlaskConical v-if="session.isLab" :size="12" aria-hidden="true" data-lab-badge />
      Lab
    </button>
  </div>
</template>
