const worksheet = document.querySelector("#shift-sheet")
const item = worksheet.elements.namedItem("item")
const time = worksheet.elements.namedItem("time")
const note = worksheet.elements.namedItem("note")
const summary = document.querySelector("#summary")
const save = document.querySelector("#save")

item.addEventListener("change", syncTime)
note.addEventListener("input", validateNote)
worksheet.addEventListener("reset", () => {
  queueMicrotask(() => {
    syncTime()
    validateNote()
  })
})

worksheet.addEventListener("submit", event => {
  event.preventDefault()
  const fields = new FormData(worksheet)
  const text = handoverText(fields)
  document.querySelector("#message").textContent = text
  save.download = `${fields.get("day")}-${item.value}.txt`
  save.href = URL.createObjectURL(new Blob([text], { type: "text/plain;charset=utf-8" }))
  summary.showModal()
})

summary.addEventListener("close", () => {
  URL.revokeObjectURL(save.href)
  save.removeAttribute("href")
})

function handoverText(fields) {
  const checks = fields.getAll("evidence")
  const stamp = fields.get("time") ? `${fields.get("time")} UTC` : "maintenance"
  const lines = [
    `North Sound · register ${fields.get("revision")}`,
    `${fields.get("day")} · ${stamp}`,
    `${item.value} · ${item.selectedOptions[0].text}`,
    `From ${fields.get("reviewer").trim()} to ${fields.get("team").trim()} (${fields.get("channel")})`,
    `Checked: ${checks.join(", ") || "none"}`,
    "",
    note.value.trim(),
  ]
  return lines.join("\n")
}

function syncTime() {
  const stamp = item.selectedOptions[0].dataset.time
  time.value = stamp ?? ""
  time.disabled = stamp === undefined
}

function validateNote() {
  const text = note.value.trim()
  const count = text === "" ? 0 : text.split(/\s+/u).length
  document.querySelector("#note-count").value = `${count} ${count === 1 ? "word" : "words"}`
  note.setCustomValidity(count === 0 ? "Enter a handover note." : "")
}

syncTime()
validateNote()
document.querySelector("#preview").disabled = false
