<script setup>
import { ref } from 'vue'
const name = ref('')
const city = ref('')
</script>

<template>
  <label>Name <input v-model.lazy="name"></label>
  <label>City <input v-model="city"></label>
</template>
