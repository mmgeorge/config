<script setup lang="ts">
import { computed, defineAsyncComponent, ref, watchEffect } from "vue"
import ReadingTable from "./ReadingTable.vue"
import StationPicker from "./StationPicker.vue"
import { heightLabel, report, timeLabel, type Reading } from "./readings"
import { needsReview, provideShiftReview } from "./useReview"

const ReviewDialog = defineAsyncComponent(() => import("./ReviewDialog.vue"))
const { pending, decision } = provideShiftReview(report.rows)
const selected = ref("")
const pendingOnly = ref(false)
const editing = ref<Reading | null>(null)
const stations = computed(() =>
  report.stations.filter(station => station.enabled && station.sensors.includes("tide")),
)
const current = computed(() => stations.value.find(station => station.code === selected.value))
const visible = computed(() => {
  const source = pendingOnly.value ? pending.value : report.rows
  return source.filter(row => selected.value === "" || row.station.code === selected.value)
})
const reviewed = computed(() => report.rows
  .filter(row => decision(row) !== undefined)
  .sort((a, b) => b.timestamp.localeCompare(a.timestamp)),
)

watchEffect(() => {
  document.title = `${current.value?.name ?? report.name} · ${pending.value.length} pending`
})
</script>

<template>
  <main>
    <header>
      <p>{{ report.name }} · Register {{ report.revision }}</p>
      <h1>Evening tide desk · marées</h1>
      <p><time datetime="2026-05-12">12 May 2026</time> · 20:00–20:30 UTC</p>
    </header>
    <StationPicker v-model="selected" :stations="stations" />
    <section aria-labelledby="slots">
      <h2 id="slots">{{ current?.name ?? "All tide stations" }}</h2>
      <label>
        <input v-model="pendingOnly" type="checkbox">
        Only unresolved estimates, outages and critical readings
      </label>
      <ReadingTable :rows="visible" @review="editing = $event">
        <template #height="{ row }">
          <strong v-if="row.band === 'critical'">{{ heightLabel(row) }}</strong>
          <em v-else-if="row.quality === 'estimated'">{{ heightLabel(row) }}</em>
          <span v-else>{{ heightLabel(row) }}</span>
        </template>
        <template #reviewAction="{ row, open }">
          <button v-if="needsReview(row)" type="button" @click="open()">
            {{ decision(row)?.outcome ?? "Review" }}
          </button>
          <span v-else>—</span>
        </template>
        <template #caption>
          {{ visible.length }} reports · heights in metres · UTC
        </template>
        <template #empty>
          <p>No matching reports. <button type="button" @click="pendingOnly = false">Show all slots</button></p>
        </template>
      </ReadingTable>
    </section>

    <aside aria-labelledby="handover">
      <h2 id="handover">{{ report.contact.team }} · {{ report.contact.channel }}</h2>
      <p role="status">{{ pending.length }} pending across all stations</p>
      <TransitionGroup tag="ul" name="note">
        <li v-for="row in reviewed" :key="row.id">
          <button type="button" @click="editing = row">
            {{ row.station.code }} · {{ timeLabel(row) }}
          </button>
          <b>{{ decision(row)?.outcome }}</b> — {{ decision(row)?.note }}
        </li>
      </TransitionGroup>
      <small>Notes stay in this tab until the page reloads.</small>
    </aside>
    <ReviewDialog v-if="editing" :key="editing.id" :row="editing" @close="editing = null" />
  </main>
</template>

<style>
body {
  margin: 0;
  font: 1rem/1.5 system-ui, sans-serif;
  background: #f5faf9;
  color: #163647;
  accent-color: #046a6e;
}
button, textarea, select { font: inherit }
button {
  cursor: pointer;
  color: #075f63;
  background: white;
  border: 1px solid;
  border-radius: .5rem;
  padding: .35rem .65rem;
}
button:disabled { cursor: default; opacity: .6 }
button:focus-visible { outline: 3px solid #b46128; outline-offset: 2px }
</style>

<style scoped>
main { max-width: 64rem; padding: 1rem; margin: auto }
aside { border-inline-start: .35rem solid #046a6e; padding-inline: 1rem }
li { margin-block: .5rem }
@media (prefers-reduced-motion: no-preference) {
  .note-enter-active, .note-leave-active { transition: opacity .16s }
  .note-enter-from, .note-leave-to { opacity: 0 }
}
</style>
