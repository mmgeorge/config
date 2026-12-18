<script setup>
defineProps({ count: Number })
</script>

<template>
  <header>
    <strong>Notes</strong>
    <small>Press N to add</small>
  </header>
  <section v-if="count === 0">
    <small>Press N to add</small>
  </section>
</template>
