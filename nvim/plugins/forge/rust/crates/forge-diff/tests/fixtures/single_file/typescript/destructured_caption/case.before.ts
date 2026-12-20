type Track = { title: string, label?: string }

/** Get the caption including its optional label. */
function describe({ title: caption, label }: Track): string {
  return label ? label + " " + caption : caption
}

const demo = describe({ title: "Keys", label: "A" })
