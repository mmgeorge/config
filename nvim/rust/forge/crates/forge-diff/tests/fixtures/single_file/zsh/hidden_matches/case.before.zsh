collect_notes() {
  emulate -L zsh
  local -a notes
  notes=("$1"/**/*.md(.N))
  print -rl -- "${notes[@]}"
}
