show_tags() {
  emulate -L zsh
  local -a tags
  tags=("${(@s:,:)1}")
  print -r -- "${(j:, :)tags}"
}
