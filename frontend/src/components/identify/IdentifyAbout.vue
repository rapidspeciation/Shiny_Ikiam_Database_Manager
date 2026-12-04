<script setup lang="ts">
// «Acerca de y licencias» of the Identificar tab (views/IdentifyView.vue): where the models come from, their
// licences (lib/publicModels.ts MODEL_PAGES, the Hugging Face model cards) and the reference photos' credit.
import { MODEL_PAGES } from '../../lib/publicModels'
import { CONTRIB_ENABLED } from '../../lib/contribConfig'
/** Signed in (`team`) or visitor server mode enabled (`serverOpen`): the tab offers «En línea (servidor)». */
defineProps<{ team?: boolean; serverOpen?: boolean }>()
</script>

<template>
  <details class="rounded-lg border border-border bg-surface p-3 text-sm">
    <summary class="cursor-pointer font-medium">{{ $t('Acerca de y licencias') }}</summary>
    <p v-if="team || serverOpen" class="mt-2 text-fg-muted">
      {{ $t('Gratis y sin fines comerciales. «En este teléfono»: la foto se analiza en este dispositivo y no sale de él. «En línea (servidor)»: la foto va al servidor del proyecto, que la analiza y no la guarda.') }}
    </p>
    <p v-else class="mt-2 text-fg-muted">
      {{ $t('Gratis y sin fines comerciales. Las fotos se analizan en este dispositivo: no se envían a ningún servidor.') }}
    </p>
    <p v-if="team && CONTRIB_ENABLED" class="mt-2 text-fg-muted" data-testid="about-contrib">
      {{ $t('«Enviar» (bajo el sexo) es aparte: solo entonces la foto y lo que usted indique se guardan en el servidor, para que el equipo los revise y entrenen los modelos. Puede borrarlos en «Mis envíos».') }}
    </p>
    <ul class="mt-2 list-disc space-y-1.5 pl-5">
      <li>
        {{ $t('Detector de alas: YOLO26n-seg de Ultralytics, ajustado por el proyecto.') }}
        <a :href="MODEL_PAGES.detector" target="_blank" rel="noopener" class="text-brand-text underline">AGPL-3.0</a> ·
        <a :href="MODEL_PAGES.detectorSource" target="_blank" rel="noopener" class="text-brand-text underline">{{ $t('código fuente') }}</a>
      </li>
      <li>
        {{ $t('Modelo «Más preciso»: BioCLIP 2.5 (Imageomics Institute), convertido a int8 por el proyecto.') }}
        <a :href="MODEL_PAGES.encoder" target="_blank" rel="noopener" class="text-brand-text underline">MIT</a> ·
        <a :href="MODEL_PAGES.upstream" target="_blank" rel="noopener" class="text-brand-text underline">{{ $t('original') }}</a>
      </li>
      <li>
        {{ $t('Modelo «Rápido y liviano»: entrenado por el proyecto para imitar a BioCLIP 2.5.') }}
        <a :href="MODEL_PAGES.small" target="_blank" rel="noopener" class="text-brand-text underline">CC BY-NC 4.0</a>
      </li>
      <li>
        {{ $t('Clasificador de especies: entrenado por el proyecto con fotos y nombres de Butterflies of America, Sangay, Noreste, Cotacachi, GBIF, iNaturalist y otras bases.') }}
        <a :href="MODEL_PAGES.head" target="_blank" rel="noopener" class="text-brand-text underline">CC BY-NC 4.0</a>
      </li>
      <li>
        <strong>Built with DINOv3.</strong>
        {{ $t('En línea (servidor) y modelo descargable «Más preciso»: el identificador combina BioCLIP 2.5-H (MIT), DINOv2 (Apache-2.0) y representaciones derivadas de Meta DINOv3 bajo la Licencia de Meta DINOv3.') }}
        <a :href="MODEL_PAGES.fusion" target="_blank" rel="noopener" class="text-brand-text underline">{{ $t('modelo en Hugging Face') }}</a> ·
        <a href="DINOv3-LICENSE.txt" target="_blank" rel="noopener" class="text-brand-text underline">{{ $t('Licencia de Meta DINOv3 (copia incluida)') }}</a> ·
        <a :href="MODEL_PAGES.dinov3License" target="_blank" rel="noopener" class="text-brand-text underline">{{ $t('Licencia de Meta DINOv3') }}</a>
      </li>
      <li v-if="team">{{ $t('También estima el sexo, en línea, en fotos de seis especies fuera de las Ithomiini (experimental, probado en mariposas vivas).') }}</li>
      <li>{{ $t('Fotos de referencia: iNaturalist, con licencias Creative Commons; bajo cada foto, su autor (enlace a la foto) y su licencia.') }}</li>
    </ul>
  </details>
</template>
