const sampleRate = 16_000
const slotSize = sampleRate / 2
const template = document.querySelector("#player")
const players = document.querySelector("#players")

for (const sequence of document.querySelectorAll(".sequence")) {
  const station = sequence.closest("article")
  const slots = Array.from(sequence.children, row => ({
    height: row.querySelector("data")?.value,
    estimated: row.querySelector("em") !== null,
  }))
  const fragment = template.content.cloneNode(true)
  const caption = fragment.querySelector("figcaption")
  const audio = fragment.querySelector("audio")
  caption.id = `${station.id}-clip`
  caption.textContent = station.querySelector("h3").textContent
  audio.setAttribute("aria-labelledby", caption.id)
  audio.querySelector("source").src = URL.createObjectURL(wave(slots))
  players.append(fragment)
  audio.load()
}

/** Encode a short mono PCM clip from the same rows used by the printed register. */
function wave(slots) {
  const byteCount = slots.length * slotSize * 2
  const bytes = new ArrayBuffer(44 + byteCount)
  const header = new DataView(bytes)

  function tag(offset, name) {
    for (const [index, letter] of Array.from(name).entries()) {
      header.setUint8(offset + index, letter.charCodeAt(0))
    }
  }

  tag(0, "RIFF")
  header.setUint32(4, byteCount + 36, true)
  tag(8, "WAVE")
  tag(12, "fmt ")
  header.setUint32(16, 16, true)
  header.setUint16(20, 1, true)
  header.setUint16(22, 1, true)
  header.setUint32(24, sampleRate, true)
  header.setUint32(28, sampleRate * 2, true)
  header.setUint16(32, 2, true)
  header.setUint16(34, 16, true)
  tag(36, "data")
  header.setUint32(40, byteCount, true)

  for (const [slot, { height, estimated }] of slots.entries()) {
    if (height === undefined) continue
    const pitch = 220 * Number(height)
    const duration = estimated ? slotSize / 2 : slotSize
    let frame = 0
    while (frame < slotSize) {
      const offset = frame % duration
      const phase = 2 * Math.PI * pitch * offset / sampleRate
      const envelope = Math.sin(Math.PI * offset / duration) ** 2
      const sample = Math.round(6000 * envelope * Math.sin(phase))
      header.setInt16(44 + 2 * (slot * slotSize + frame), sample, true)
      frame += 1
    }
  }
  return new Blob([bytes], { type: "audio/wav" })
}
