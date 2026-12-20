<script setup>
import { ref } from "vue"

const city = ref("Paris")
const stops = ["Lille", "Paris"]
</script>

<template>
  <p>{{ city }}</p>
  <ul>
    <li v-for="city in stops" :key="city">{{ city }}</li>
  </ul>
</template>
