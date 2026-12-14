<script setup lang="ts">
import RowDrawer from '../RowDrawer.vue'
import TabHistory from '../history/TabHistory.vue'
import type { Table, TableRow } from '../../lib/types'

/**
 * Shared tab history dialog + full-row editor drawer mounted at the root of
 * insectary card workflows (`DeathsCards`, `EmergedCards`, `TubesCards`).
 */
withDefaults(
  defineProps<{
    showHistory: boolean
    historyTitle: string
    historyPurpose: string
    drawerRow: TableRow | null
    table: Table | undefined
    module: string
    options: Record<string, string[]>
    lockedFields?: string[]
  }>(),
  { lockedFields: () => [] },
)
const emit = defineEmits<{ closeHistory: []; closeDrawer: []; changed: [] }>()
</script>

<template>
  <TabHistory v-if="showHistory" :title="historyTitle" :purpose="historyPurpose" @close="emit('closeHistory')" />
  <RowDrawer
    v-if="drawerRow && table"
    :module="module"
    :row-id="drawerRow.id"
    :rows="table.rows"
    :creates="[]"
    :columns="table.columns"
    :options="options"
    :locked-fields="lockedFields"
    :create-formulas="[]"
    label-field="Insectary_ID"
    @close="emit('closeDrawer')"
    @changed="emit('changed')"
  />
</template>
