<script setup lang="ts">
import type { Station } from "./readings"

defineProps<{
  station: Station
}>()
</script>

<template>
  <dl :class="$style.limits">
    <div>
      <dt>Interval</dt>
      <dd>{{ station.interval }} min</dd>
    </div>
    <div>
      <dt>Warning</dt>
      <dd>{{ station.levels.warning.toFixed(2) }} m</dd>
    </div>
    <div>
      <dt>Critical</dt>
      <dd>{{ station.levels.critical.toFixed(2) }} m</dd>
    </div>
    <div>
      <dt>Sensors</dt>
      <dd>{{ station.sensors.join(" · ") }}</dd>
    </div>
  </dl>
</template>

<style module>
.limits {
  display: flex;
  flex-wrap: wrap;
  gap: 2rem;
  margin: 0;
  padding: 1rem;
  background: #e0f1ef;
}
.limits dt { font-weight: 600 }
.limits dd {
  margin: 0;
  font-variant-numeric: tabular-nums
}
</style>
