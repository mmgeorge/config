<script setup lang="ts">
import { computed, ref, type VNodeChild } from "vue"
import { heightLabel, timeLabel, type Reading } from "./readings"

type ActionCell = {
  row: Reading
  open: () => void
}

const props = defineProps<{
  rows: readonly Reading[]
}>()
const emit = defineEmits<{
  review: [row: Reading]
}>()
defineSlots<{
  caption?(): VNodeChild
  height?(cell: { row: Reading }): VNodeChild
  reviewAction?(cell: ActionCell): VNodeChild
  empty?(): VNodeChild
}>()

const newestFirst = ref(true)
const ordered = computed(() => {
  const direction = newestFirst.value ? -1 : 1
  return [...props.rows].sort((left, right) =>
    direction * left.timestamp.localeCompare(right.timestamp)
    || left.station.code.localeCompare(right.station.code),
  )
})
</script>

<template>
  <div class="ledger" tabindex="0" role="region" aria-label="Station readings">
    <table v-if="ordered.length">
      <caption><slot name="caption">Tide observations</slot></caption>
      <thead>
        <tr>
          <th scope="col" :aria-sort="newestFirst ? 'descending' : 'ascending'">
            <button type="button" @click="newestFirst = !newestFirst">
              UTC {{ newestFirst ? "↓" : "↑" }}
            </button>
          </th>
          <th scope="col">Station</th>
          <th scope="col">Height</th>
          <th scope="col">Quality</th>
          <th scope="col">Band</th>
          <th scope="col">Decision</th>
        </tr>
      </thead>
      <tbody>
        <tr v-for="row in ordered" :key="row.id" :data-band="row.band">
          <th scope="row"><time :datetime="row.timestamp">{{ timeLabel(row) }}</time></th>
          <td>{{ row.station.name }}</td>
          <td><slot name="height" :row="row">{{ heightLabel(row) }}</slot></td>
          <td>{{ row.quality }}</td>
          <td>{{ row.band }}</td>
          <td>
            <slot name="reviewAction" :row="row" :open="() => emit('review', row)">
              <button type="button" @click="emit('review', row)">Open</button>
            </slot>
          </td>
        </tr>
      </tbody>
    </table>
    <slot v-else name="empty">No observations.</slot>
  </div>
</template>

<style scoped>
.ledger { margin-block: 1rem; overflow-x: auto }
table { width: 100%; border-collapse: collapse; font-variant-numeric: tabular-nums }
td, th, caption { padding: .55rem; text-align: start }
td, th { border-block-end: 1px solid #c4d9df }
[data-band="warning"] { background: #fff6dc }
[data-band="critical"] { background: #ffdfcf }
[data-band="unknown"] { background: #e1e7f3 }
td :slotted(strong) { color: #802c16 }
</style>
