type Track = { title: string, label?: string }

/** Get the caption including its optional label. */
function describe({ title: heading, label }: Track): string {
  return label ? label + " " + heading : heading
}

const demo = describe({ title: "Keys", label: "A" })
