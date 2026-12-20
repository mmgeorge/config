<script setup>
const emit = defineEmits(['cancel', 'save'])
</script>

<template>
  <footer>
    <button @click="emit('cancel')">Discard</button>
    <button @click="emit('save')">Save</button>
  </footer>
</template>
