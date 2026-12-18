collect_notes() {
  emulate -L zsh
  local -a notes
  notes=("$1"/**/*.md(.ND))
  print -rl -- "${notes[@]}"
}
