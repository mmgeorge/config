<template>
  <p class="compact"><b>{{ length }}</b> <i>cm</i></p>
  <p class="full"><b>{{ length }}</b> <i>centimeters</i></p>
</template>

<script setup>
defineProps({ length: Number })
</script>
