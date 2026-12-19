<script setup>
import { ref } from "vue"

const destination = ref("Paris")
const stops = ["Lille", "Paris"]
</script>

<template>
  <p>{{ destination }}</p>
  <ul>
    <li v-for="city in stops" :key="city">{{ city }}</li>
  </ul>
</template>
