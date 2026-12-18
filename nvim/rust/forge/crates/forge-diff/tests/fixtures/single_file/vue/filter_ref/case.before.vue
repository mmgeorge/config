<script setup lang="ts">
import { ref } from "vue"

const query = ref("")
</script>

<template>
  <input v-model="query" placeholder="Enter query">
  <output>{{ query }}</output>
</template>
