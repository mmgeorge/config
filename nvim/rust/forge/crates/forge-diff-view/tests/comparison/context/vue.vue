<template>
  <aside>Help</aside>
  <section>
    <form>
      <input v-model="title" />
      <input v-model="room" />
      <input v-model="date" />
      <input v-model="host" />
      <input v-model="seats" max="75" />
    </form>
  </section>
</template>
