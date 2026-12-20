<script setup>
import { computed } from 'vue'
const props = defineProps({ grams: Number })
const kilos = computed(() => props.grams / 1000)
</script>

<template>
  <output :data-grams="props.grams">{{ kilos }} kg</output>
</template>
