<script setup lang="ts">
import { computed, onBeforeUnmount, onMounted, ref, watch } from 'vue'
import { Camera, CameraOff, ClipboardPaste, Flashlight, ImageUp, Loader2, Pause, Play, Plus, ScanLine, SwitchCamera, Volume2, VolumeX, ZoomIn } from 'lucide-vue-next'
import type { Scanner } from '../../composables/useScanner'
import type { ScanMode } from '../../lib/scan/worker'
import { isTubeId } from '../../lib/rack/wells'
import { theme } from '../../lib/theme'
import { t } from '../../lib/i18n'

/**
 * The camera: off it is one row of buttons; on, the picture with what is read drawn over it (a green dot on each code
 * read, an amber ring on each one seen and not read, or the frame a single tube goes in), one hint at a time, and the
 * box to type an ID, which also takes a USB reader's.
 */
const props = defineProps<{ scanner: Scanner; mode: ScanMode; prefix: string }>()
const emit = defineEmits<{ typed: [id: string]; files: [files: File[], from: 'upload' | 'paste']; notice: [message: string] }>()
const { video, stream, devices, problem, state, stopped, hint, overlay, frameSize, reading, photoProgress, decoderFailed, torch, zoomed, sound } = props.scanner

const element = ref<HTMLVideoElement>()
const canvas = ref<HTMLCanvasElement>()
const picker = ref<HTMLInputElement>()
const on = computed(() => state.value !== 'off')
watch([stream, element], ([s, v]) => {
  video.value = v ?? null
  if (!v) return
  v.srcObject = s
  if (s) void v.play().catch(() => {})
})

// ---------------------------------------------------------------- over the picture
/** The dots at the size the picture is shown: it fills its box, cut at the edges (object-cover). */
function draw() {
  const c = canvas.value
  const box = c?.parentElement
  const ctx = c?.getContext('2d')
  if (!c || !box || !ctx) return
  const ratio = window.devicePixelRatio || 1
  const [w, h] = [box.clientWidth, box.clientHeight]
  if (c.width !== Math.round(w * ratio)) c.width = Math.round(w * ratio)
  if (c.height !== Math.round(h * ratio)) c.height = Math.round(h * ratio)
  ctx.setTransform(ratio, 0, 0, ratio, 0, 0)
  ctx.clearRect(0, 0, w, h)
  const { width, height } = frameSize.value
  if (props.mode !== 'rack' || !width || !overlay.value.length) return
  const k = Math.max(w / width, h / height)
  const [x0, y0] = [(w - width * k) / 2, (h - height * k) / 2]
  for (const dot of overlay.value) {
    ctx.beginPath()
    ctx.arc(x0 + dot.x * k, y0 + dot.y * k, dot.status === 'unread' ? 7 : 5, 0, Math.PI * 2)
    // On a photo, so the same in both themes: a dark edge keeps them apart from white tubes.
    if (dot.status === 'unread') {
      ctx.lineWidth = 5
      ctx.strokeStyle = 'rgb(28 25 23 / 0.7)'
      ctx.stroke()
      ctx.lineWidth = 2.5
      ctx.strokeStyle = '#fbbf24'
      ctx.stroke()
    } else {
      ctx.fillStyle = dot.status === 'rack' ? '#ffffff' : '#34d399'
      ctx.fill()
      ctx.lineWidth = 1.5
      ctx.strokeStyle = 'rgb(28 25 23 / 0.8)'
      ctx.stroke()
    }
  }
}
watch([overlay, frameSize, () => props.mode, theme], draw, { flush: 'post' })
let sizes: ResizeObserver | undefined
onMounted(() => {
  if (typeof ResizeObserver === 'undefined') return
  sizes = new ResizeObserver(draw)
  watch(canvas, (now, _before, clean) => {
    if (!now?.parentElement) return
    const box = now.parentElement
    sizes!.observe(box)
    clean(() => sizes!.unobserve(box))
  }, { immediate: true })
})
onBeforeUnmount(() => {
  sizes?.disconnect()
  video.value = null
})

/** Several photos take a while: which one is being read. */
const progressText = computed(() => {
  const p = photoProgress.value
  return p && p.total > 1 ? t('Leyendo foto {n} de {total}…', { n: p.current, total: p.total }) : ''
})
const hintText = computed(() => {
  if (reading.value) return progressText.value || t('Leyendo…')
  if (state.value === 'paused') return t('En pausa')
  if (hint.value === 'closer') return t('Acércate')
  if (hint.value === 'tilt') return t('Inclina un poco')
  if (hint.value === 'hold') return t('No lo muevas')
  return ''
})
const problemText = computed(() => {
  if (decoderFailed.value) return t('El lector de códigos no arrancó.')
  switch (problem.value) {
    case 'denied': return t('Sin permiso para usar la cámara: permítelo en el navegador (el ícono junto a la dirección) y vuelve a intentar.')
    case 'none': return t('No se encontró ninguna cámara en este equipo.')
    case 'busy': return t('La cámara está ocupada por otro programa (una videollamada…): ciérralo y vuelve a intentar.')
    case 'insecure': return t('El navegador solo abre la cámara en una dirección segura (https://).')
    case 'other': return t('No se pudo abrir la cámara.')
    default: return ''
  }
})
const stoppedText = computed(() =>
  stopped.value === 'idle' ? t('Cámara apagada: 90 s sin un tubo nuevo') : stopped.value === 'complete' ? t('Rack completo: cámara apagada') : '',
)

// ---------------------------------------------------------------- an ID typed, or from a USB reader
const typed = ref(props.prefix)
const box = ref<HTMLInputElement>()
watch(() => props.prefix, (now, before) => {
  if (!typed.value || typed.value === before) typed.value = now
})
/** A USB reader types the whole ID after the series already in the box: only the last ID counts. */
const candidate = computed(() => {
  const text = typed.value.replace(/\s+/g, '').toUpperCase()
  // The series alone, as it is offered, is not a tube, whatever its length.
  if (text === props.prefix) return ''
  return isTubeId(text) ? text : (/[A-Z]{2}\d{6,10}$/.exec(text)?.[0] ?? '')
})
function add() {
  if (!candidate.value) return void box.value?.focus()
  emit('typed', candidate.value)
  typed.value = props.prefix
  box.value?.focus()
}
function chosen(event: Event) {
  const input = event.target as HTMLInputElement
  if (input.files?.length) emit('files', [...input.files], 'upload')
  input.value = ''
}
async function pasteImage() {
  if (reading.value) return
  if (!navigator.clipboard?.read) {
    emit('notice', t('Pulsa Ctrl+V para pegar una imagen'))
    return
  }
  try {
    const items = await navigator.clipboard.read()
    const files: File[] = []
    for (const item of items) {
      const type = item.types.find(kind => kind.startsWith('image/'))
      if (!type) continue
      const blob = await item.getType(type)
      const ext = type.split('/')[1]?.replace(/[^a-z0-9]/gi, '') || 'png'
      files.push(new File([blob], `clipboard-${files.length + 1}.${ext}`, { type }))
    }
    if (files.length) emit('files', files, 'paste')
    else emit('notice', t('No hay ninguna imagen en el portapapeles'))
  } catch {
    emit('notice', t('Pulsa Ctrl+V para pegar una imagen'))
  }
}
</script>

<template>
  <section class="flex flex-col gap-2" :aria-label="$t('Cámara')">
    <div v-if="on" class="scan-view" :class="mode === 'rack' ? 'is-rack' : 'is-single'" data-preview>
      <video ref="element" autoplay muted playsinline class="absolute inset-0 h-full w-full object-cover" />
      <canvas ref="canvas" class="pointer-events-none absolute inset-0 h-full w-full" aria-hidden="true" />
      <div v-if="mode === 'single' && state === 'live'" class="reticle" aria-hidden="true"><span /></div>
      <p v-if="state === 'starting'" class="absolute inset-0 flex items-center justify-center gap-2 text-sm text-on-photo">
        <Loader2 :size="18" class="animate-spin" /> {{ $t('Abriendo la cámara…') }}
      </p>
      <p v-if="hintText" class="absolute top-2 left-1/2 -translate-x-1/2 rounded-full bg-black/75 px-3 py-1 text-sm font-medium text-white" role="status" data-hint>{{ hintText }}</p>
      <div v-if="state !== 'starting'" class="side">
        <button v-if="torch !== null" type="button" class="icon" :class="{ 'is-on': torch }" :aria-pressed="torch" :aria-label="$t('Linterna')" :title="$t('Linterna')" @click="scanner.toggleTorch()"><Flashlight :size="20" /></button>
        <button v-if="zoomed !== null" type="button" class="icon" :class="{ 'is-on': zoomed }" :aria-pressed="zoomed" :aria-label="$t('Zoom 2×')" :title="$t('Zoom 2×')" @click="scanner.toggleZoom()"><ZoomIn :size="20" /></button>
        <button v-if="devices.length > 1" type="button" class="icon" :aria-label="$t('Cambiar de cámara')" :title="$t('Cambiar de cámara')" @click="scanner.switchCamera()"><SwitchCamera :size="20" /></button>
        <button type="button" class="icon" :aria-pressed="sound" :aria-label="$t('Sonido')" :title="$t('Sonido')" @click="sound = !sound"><component :is="sound ? Volume2 : VolumeX" :size="20" /></button>
      </div>
    </div>

    <div class="flex flex-wrap items-center gap-1.5">
      <template v-if="!on">
        <button type="button" class="btn-primary min-h-11 flex-1 px-2 text-base whitespace-nowrap" data-camera-on @click="scanner.startCamera()">
          <Camera :size="20" /> {{ $t('Encender cámara') }}
        </button>
        <button type="button" class="btn min-h-11 whitespace-nowrap px-2.5" :disabled="reading" data-upload @click="picker?.click()">
          <Loader2 v-if="reading" :size="18" class="animate-spin" /><ImageUp v-else :size="18" /> {{ $t('Subir fotos') }}
        </button>
        <button type="button" class="btn min-h-11 px-2.5" :disabled="reading" :title="$t('Pegar imagen (Ctrl+V)')" :aria-label="$t('Pegar imagen (Ctrl+V)')" data-paste-image @click="pasteImage">
          <ClipboardPaste :size="18" /><span class="hidden sm:inline">{{ $t('Pegar') }}</span>
        </button>
      </template>
      <!-- On a phone these fit in one row without their icons, and the wells stay in sight below. -->
      <template v-else>
        <button type="button" class="btn min-h-11 max-sm:px-2" data-camera-off @click="scanner.stopCamera()"><CameraOff :size="18" class="max-sm:hidden" /> {{ $t('Apagar') }}</button>
        <button v-if="state === 'paused'" type="button" class="btn-primary min-h-11 max-sm:px-2" @click="scanner.startCamera()"><Play :size="18" class="max-sm:hidden" /> {{ $t('Seguir') }}</button>
        <button v-else type="button" class="btn min-h-11 max-sm:px-2" :disabled="state !== 'live'" @click="scanner.pauseCamera()"><Pause :size="18" class="max-sm:hidden" /> {{ $t('Pausar') }}</button>
        <button type="button" class="btn min-h-11 max-sm:px-2" :disabled="reading || state === 'starting'" :title="$t('Lee esta imagen con todos los métodos')" @click="scanner.sharpPhoto()"><ScanLine :size="18" class="max-sm:hidden" /> {{ $t('Foto nítida') }}</button>
        <button type="button" class="icon ml-auto" :aria-label="$t('Pegar imagen (Ctrl+V)')" :title="$t('Pegar imagen (Ctrl+V)')" :disabled="reading" data-paste-image @click="pasteImage"><ClipboardPaste :size="20" /></button>
        <button type="button" class="icon" :aria-label="$t('Subir fotos')" :title="$t('Subir fotos')" :disabled="reading" @click="picker?.click()"><ImageUp :size="20" /></button>
      </template>
      <input ref="picker" type="file" accept="image/*" multiple class="hidden" data-photos @change="chosen" />
    </div>

    <p v-if="progressText && !on" class="flex items-center gap-2 rounded-md bg-brand-soft px-3 py-2 text-sm font-medium text-brand-text tabular-nums" role="status" data-photo-progress><Loader2 :size="16" class="animate-spin" /> {{ progressText }}</p>
    <p v-if="problemText" role="alert" class="flex items-center gap-2 rounded-md bg-red-50 px-3 py-2 text-sm text-error-text">
      <span class="flex-1">{{ problemText }}</span>
      <button v-if="decoderFailed" type="button" class="btn min-h-11" @click="scanner.prepare()">{{ $t('Reintentar') }}</button>
    </p>
    <p v-else-if="stoppedText && !on" class="text-sm text-fg-muted" role="status">{{ stoppedText }}</p>

    <!-- With the camera on a whole rack, the grid takes this place on a phone. -->
    <form class="flex gap-1.5" :class="{ 'max-lg:hidden': on && mode === 'rack' }" @submit.prevent="add">
      <input
        ref="box"
        v-model="typed"
        class="field-input min-h-11 flex-1 font-mono text-base uppercase"
        autocomplete="off"
        autocapitalize="characters"
        spellcheck="false"
        enterkeyhint="done"
        :placeholder="$t('Escribir ID')"
        :aria-label="$t('ID del tubo')"
        data-typed
      />
      <button type="submit" class="btn min-h-11 px-4" :disabled="!candidate"><Plus :size="18" /> {{ $t('Añadir') }}</button>
    </form>
  </section>
</template>

<style scoped>
.scan-view {
  position: relative;
  overflow: hidden;
  width: 100%;
  border-radius: 0.6rem;
  background: var(--photo-mat);
}
/* The grid stays on screen below the picture on a phone. */
.is-rack {
  height: min(27vh, 15rem);
}
.is-single {
  height: min(26vh, 14rem);
}
@media (min-width: 1024px) {
  .is-rack,
  .is-single {
    height: min(36vh, 19rem);
  }
}
/* On a phone the eight rows of wells fit below it, or most of them on a short one. */
@media (max-width: 639px) {
  .is-rack {
    height: clamp(8.5rem, 22.5vh, 12rem);
  }
}
/* Where a tube goes: its side label along the line, or its bottom in the middle. */
.reticle {
  position: absolute;
  inset: 0;
  display: grid;
  place-items: center;
  pointer-events: none;
}
.reticle span {
  position: relative;
  width: 56%;
  height: 46%;
  border: 2px solid white;
  border-radius: 0.6rem;
  box-shadow: 0 0 0 100vmax rgb(0 0 0 / 0.35);
}
.reticle span::after {
  content: '';
  position: absolute;
  top: 50%;
  right: 6%;
  left: 6%;
  height: 2px;
  background: #34d399;
}
.side {
  position: absolute;
  right: 0.4rem;
  bottom: 0.4rem;
  display: flex;
  gap: 0.35rem;
}
.icon {
  display: grid;
  width: 2.75rem;
  height: 2.75rem;
  place-items: center;
  border: 1px solid var(--border-strong);
  border-radius: 0.4rem;
  background: var(--surface);
  color: var(--fg-muted);
}
.icon:hover {
  background: var(--surface-sunken);
  color: var(--fg);
}
.icon.is-on {
  border-color: var(--brand);
  background: var(--brand);
  color: var(--on-brand);
}
</style>
