<script setup>
const emit = defineEmits(['discard', 'save'])
</script>

<template>
  <footer>
    <button @click="emit('discard')">Discard</button>
    <button @click="emit('save')">Save</button>
  </footer>
</template>
