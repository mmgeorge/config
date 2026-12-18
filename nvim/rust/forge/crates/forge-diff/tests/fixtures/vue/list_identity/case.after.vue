<script setup>
defineProps({ tasks: Array })
</script>

<template>
  <ol>
    <li v-for="(task, index) in tasks" :key="task.id">
      {{ index + 1 }}. {{ task.title }}
    </li>
  </ol>
</template>
