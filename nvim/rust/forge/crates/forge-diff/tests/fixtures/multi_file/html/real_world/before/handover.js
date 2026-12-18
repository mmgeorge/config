const worksheet = document.querySelector("#worksheet")
const item = worksheet.elements.namedItem("item")
const time = worksheet.elements.namedItem("time")
const note = worksheet.elements.namedItem("note")
const summary = document.querySelector("#summary")
const save = document.querySelector("#save")

item.addEventListener("change", syncTime)
note.addEventListener("input", countWords)
worksheet.addEventListener("reset", () => {
  queueMicrotask(() => {
    syncTime()
    countWords()
  })
})

worksheet.addEventListener("submit", event => {
  event.preventDefault()
  const fields = new FormData(worksheet)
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
  const text = lines.join("\n")
  document.querySelector("#message").textContent = text
  save.download = `${fields.get("day")}-${item.value}.txt`
  save.href = URL.createObjectURL(new Blob([text], { type: "text/plain;charset=utf-8" }))
  summary.showModal()
})

summary.addEventListener("close", () => {
  URL.revokeObjectURL(save.href)
  save.removeAttribute("href")
})

function syncTime() {
  const stamp = item.selectedOptions[0].dataset.time
  time.value = stamp ?? ""
  time.disabled = stamp === undefined
}

function countWords() {
  const text = note.value.trim()
  const count = text === "" ? 0 : text.split(/\s+/u).length
  document.querySelector("#words").value = `${count} ${count === 1 ? "word" : "words"}`
  note.setCustomValidity(count === 0 ? "Enter a handover note." : "")
}

syncTime()
countWords()
document.querySelector("#preview").disabled = false
