<script setup>
const title = "No selection"
</script>

<template>
  <BookPicker>
    <template #item="{ title: caption }">
      <b>{{ caption }}</b>
    </template>
    <template #empty>{{ title }}</template>
  </BookPicker>
</template>
