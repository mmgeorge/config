<script setup>
import Timeline from './Timeline.vue'
defineProps({ open: Boolean })
</script>

<template>
  <h2 v-show="open">Activity</h2>
  <Timeline v-if="open" />
</template>
