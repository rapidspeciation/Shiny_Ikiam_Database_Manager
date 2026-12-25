<script setup lang="ts">
import { defineAsyncComponent, onBeforeUnmount, onMounted, ref } from 'vue'
import type { EChartsCoreOption } from 'echarts/core'

/**
 * One Apache ECharts figure. The charting library (about 650 kB) is loaded on its
 * own, when the first figure nears the screen, so a page shows its text and numbers
 * without waiting for it; the figure's space is kept meanwhile.
 */
const EChartCanvas = defineAsyncComponent(() => import('./EChartCanvas.vue'))
withDefaults(defineProps<{ option: EChartsCoreOption; height?: number }>(), { height: 240 })

const root = ref<HTMLElement>()
const near = ref(typeof IntersectionObserver === 'undefined')
let observer: IntersectionObserver | null = null
onMounted(() => {
  if (near.value || !root.value) return
  observer = new IntersectionObserver(
    entries => {
      if (!entries.some(e => e.isIntersecting)) return
      near.value = true
      observer?.disconnect()
    },
    { rootMargin: '300px 0px' },
  )
  observer.observe(root.value)
})
onBeforeUnmount(() => observer?.disconnect())
</script>

<template>
  <div ref="root" class="w-full min-w-0" :style="{ height: `${height}px` }">
    <EChartCanvas v-if="near" :option="option" :height="height" />
  </div>
</template>
