<script setup lang="ts">
import { ref } from "vue"

const term = ref("")
</script>

<template>
  <input v-model="term" placeholder="Enter query">
  <output>{{ term }}</output>
</template>
