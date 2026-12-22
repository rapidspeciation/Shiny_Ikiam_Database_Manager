<script setup lang="ts">
import { QrCode, TestTubeDiagonal } from 'lucide-vue-next'
import type { ScanPhoto } from '../../composables/scanPhotos'

/** The photos the section was read from, in the order they were read; one pressed opens large, with its codes marked. */
defineProps<{ photos: readonly ScanPhoto[] }>()
defineEmits<{ open: [id: number] }>()
</script>

<template>
  <section class="rounded-lg border border-border-strong bg-surface p-2.5" :aria-label="$t('Fotos usadas')" data-photo-strip>
    <h2 class="mb-2 flex flex-wrap items-baseline gap-x-2 text-sm">
      <span class="font-semibold text-fg">{{ $t('Fotos usadas') }} <span class="tabular-nums">({{ photos.length }})</span></span>
      <span class="text-xs text-fg-muted">{{ $t('Toca una foto para ver los códigos detectados') }}</span>
    </h2>
    <ul class="scroll-row flex gap-2 pt-0.5 pb-1.5">
      <li v-for="(p, k) in photos" :key="p.id" class="flex-none">
        <button type="button" class="card" :aria-label="$t('Ver la foto {n}', { n: k + 1 })" :data-photo="p.id" @click="$emit('open', p.id)">
          <span class="picture"><img :src="p.url" alt="" draggable="false" /><span class="number">{{ k + 1 }}</span></span>
          <span class="flex h-7 items-center justify-between gap-1 px-1.5 text-[13px] text-fg">
            <span class="flex items-center gap-1" :title="$tn(p.solvedCount, '{n} tubo', '{n} tubos')" data-photo-tubes><TestTubeDiagonal :size="14" class="text-success-text" /><strong class="tabular-nums">{{ p.solvedCount }}</strong></span>
            <span v-if="p.rackCode" class="code" :title="`${$t('Código del rack')} ${p.rackCode}`" data-photo-code><QrCode :size="13" /> Rack</span>
          </span>
        </button>
      </li>
    </ul>
  </section>
</template>

<style scoped>
.card {
  display: block;
  overflow: hidden;
  width: 8rem;
  border: 1px solid var(--border-control);
  border-radius: 0.5rem;
  background: var(--surface);
  text-align: left;
  transition: transform 0.15s, box-shadow 0.15s, border-color 0.15s;
}
.picture {
  position: relative;
  display: block;
  overflow: hidden;
  aspect-ratio: 16 / 10;
  background: var(--photo-mat);
}
.picture img {
  width: 100%;
  height: 100%;
  object-fit: cover;
  transition: transform 0.25s;
}
.number {
  position: absolute;
  top: 0.25rem;
  left: 0.25rem;
  min-width: 1.35rem;
  border-radius: 0.3rem;
  background: rgb(0 0 0 / 0.72);
  padding: 0 0.3rem;
  text-align: center;
  font-size: 13px;
  font-weight: 600;
  line-height: 1.35rem;
  color: white;
}
/* The same cyan as the code's box on the photo (ScanPhotoViewer.vue), with a dark label in both themes. */
.code {
  display: inline-flex;
  align-items: center;
  gap: 0.2rem;
  border-radius: 9999px;
  background: #06b6d4;
  padding: 0 0.4rem;
  font-size: 12px;
  font-weight: 600;
  line-height: 1.25rem;
  color: #083344;
}
@media (hover: hover) {
  .card:hover {
    border-color: var(--brand-text);
    box-shadow: 0 4px 12px var(--shadow);
    transform: translateY(-2px);
  }
  .card:hover img {
    transform: scale(1.06);
  }
}
.card:active {
  border-color: var(--brand-text);
  box-shadow: none;
  transform: scale(0.97);
}
@media (prefers-reduced-motion: reduce) {
  .card,
  .picture img {
    transition: none;
  }
}
</style>
