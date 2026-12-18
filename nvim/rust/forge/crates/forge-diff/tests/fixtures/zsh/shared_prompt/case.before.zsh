label=backup
report_snapshot() {
  emulate -L zsh
  local label=$1
  print -r -- "snapshot $label"
}
report_snapshot "evening"
print -r -- "finished $label"
