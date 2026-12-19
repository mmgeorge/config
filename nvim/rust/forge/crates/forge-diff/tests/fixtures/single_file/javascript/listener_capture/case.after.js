const delay = 250

export function schedule(queue, batch) {
  const interval = batch.interval
  queue.on("sample", item => item.defer(interval))
  queue.after(delay, () => batch.flush())
}
