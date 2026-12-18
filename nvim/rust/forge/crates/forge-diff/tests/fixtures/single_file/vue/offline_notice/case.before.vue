<script setup>
defineProps({ busy: Boolean, offline: Boolean })
</script>

<template>
  <p v-if="busy">Loading…</p>
  <slot v-else />
</template>
