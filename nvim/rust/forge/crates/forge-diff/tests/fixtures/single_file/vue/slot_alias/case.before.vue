<script setup>
const title = "No selection"
</script>

<template>
  <BookPicker>
    <template #item="{ title: label }">
      <b>{{ label }}</b>
    </template>
    <template #empty>{{ title }}</template>
  </BookPicker>
</template>
