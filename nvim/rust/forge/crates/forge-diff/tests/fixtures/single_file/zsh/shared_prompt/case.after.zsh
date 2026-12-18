label=backup
report_snapshot() {
  emulate -L zsh
  local caption=$1
  print -r -- "snapshot $caption"
}
report_snapshot "evening"
print -r -- "finished $label"
