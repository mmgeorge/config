<script lang="ts">
import { defineComponent, type PropType } from "vue"
import StationLimits from "./StationLimits.vue"
import type { Station } from "./readings"

const stationList: PropType<readonly Station[]> = Array

export default defineComponent({
  name: "StationPicker",
  components: { StationLimits },
  props: {
    stations: {
      type: stationList,
      required: true,
    },
    modelValue: {
      type: String,
      required: true,
    },
  },
  emits: {
    "update:modelValue": (code: string) => typeof code === "string",
  },
  data() {
    return { expanded: false }
  },
  computed: {
    current(): Station | undefined {
      return this.stations.find(station => station.code === this.modelValue)
    },
    heading(): string {
      return this.current ? `Limits for ${this.current.name}` : "Station limits"
    },
  },
  watch: {
    modelValue(code: string) {
      if (code === "") this.expanded = false
    },
  },
  methods: {
    choose(code: string): void {
      if (code === "" || this.stations.some(station => station.code === code)) {
        this.$emit("update:modelValue", code)
      }
    },
  },
})
</script>

<template>
  <nav aria-label="Station filter" @keydown.esc="choose('')">
    <button type="button" :aria-pressed="modelValue === ''" @click="choose('')">
      All stations
    </button>
    <button
      v-for="station in stations"
      :key="station.code"
      type="button"
      :aria-pressed="modelValue === station.code"
      @click="choose(station.code)"
    >
      {{ station.name }}
    </button>
    <button
      v-if="current"
      type="button"
      :aria-expanded="expanded"
      aria-controls="limits"
      @click="expanded = !expanded"
    >
      {{ heading }}
    </button>
    <Transition name="limits">
      <StationLimits v-if="current" v-show="expanded" id="limits" :station="current" />
    </Transition>
  </nav>
</template>

<style scoped>
nav { display: flex; gap: .75rem; flex-wrap: wrap }
button[aria-pressed="true"] { background: #075f63; color: white }
#limits { flex-basis: 100% }
@media (prefers-reduced-motion: no-preference) {
  .limits-enter-active, .limits-leave-active { transition: opacity .2s }
  .limits-enter-from, .limits-leave-to { opacity: 0 }
}
</style>
