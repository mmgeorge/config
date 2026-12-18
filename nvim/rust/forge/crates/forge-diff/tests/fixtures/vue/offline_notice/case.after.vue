<script setup>
defineProps({ busy: Boolean, offline: Boolean })
</script>

<template>
  <p v-if="offline">Offline</p>
  <p v-else-if="busy">Loading…</p>
  <slot v-else />
</template>
