<script setup lang="ts">
import { onBeforeUnmount, onMounted, reactive, ref, useId, type Directive } from "vue"
import { heightLabel, timeLabel, type Reading } from "./readings"
import { useReview, type Decision } from "./useReview"

const props = defineProps<{ row: Reading }>()
const emit = defineEmits<{ close: [] }>()
const { decision, record, reopen } = useReview()
const existing = decision(props.row)
const draft = reactive<{ outcome: Decision["outcome"], note: string }>({
  outcome: existing?.outcome ?? "investigate",
  note: existing?.note ?? "",
})
const heading = useId()
const modal = ref<HTMLDialogElement | null>(null)
const vSelectText: Directive<HTMLTextAreaElement> = {
  mounted(field) {
    field.addEventListener("focus", selectText)
  },
  unmounted(field) {
    field.removeEventListener("focus", selectText)
  },
}

onMounted(() => modal.value?.showModal())
onBeforeUnmount(() => modal.value?.close())

/** Select the existing note when the operator focuses the editor. */
function selectText(this: HTMLTextAreaElement): void {
  this.select()
}

/** Save only a complete review so the parent can safely remove the pending row. */
function save(): void {
  const note = draft.note.trim()
  if (!note) return
  const result: Decision = { outcome: draft.outcome, note }
  record(props.row, result)
  modal.value?.close()
}

/** Send this row back to the review queue for another operator. */
function undo(): void {
  reopen(props.row)
  modal.value?.close()
}
</script>

<template>
  <Teleport to="body">
    <dialog ref="modal" :aria-labelledby="heading" @close="emit('close')">
      <h2 :id="heading">{{ row.station.name }} · {{ timeLabel(row) }} UTC</h2>
      <p>{{ heightLabel(row) }} · {{ row.quality }} · {{ row.band }}</p>
      <form @submit.prevent="save">
        <fieldset>
          <legend>Handover decision</legend>
          <label>
            <input v-model="draft.outcome" type="radio" value="confirmed">
            Confirmed
          </label>
          <label>
            <input v-model="draft.outcome" type="radio" value="investigate">
            Request investigation
          </label>
        </fieldset>
        <label>
          Note for the next operator
          <textarea
            v-model="draft.note"
            v-select-text
            rows="5"
            required
            autofocus
            @keydown.ctrl.enter.prevent="save"
          ></textarea>
        </label>
        <footer>
          <button type="submit" :disabled="!draft.note.trim()">Save decision</button>
          <button v-if="existing" type="button" @click="undo">Reopen</button>
          <button type="button" @click="modal?.close()">Cancel</button>
        </footer>
      </form>
    </dialog>
  </Teleport>
</template>

<style scoped>
dialog {
  width: min(30rem, 88vw);
  color: inherit;
  border: 1px solid #aac3ca;
  border-radius: 1rem;
}
dialog::backdrop { background: rgb(22 54 71 / 45%) }
textarea { display: block; width: 100%; box-sizing: border-box }
fieldset { margin-block: 1rem }
footer { display: flex; flex-wrap: wrap; gap: .5rem; margin-top: 1rem }
button[type="submit"] { background: #075f63; color: white }
</style>
