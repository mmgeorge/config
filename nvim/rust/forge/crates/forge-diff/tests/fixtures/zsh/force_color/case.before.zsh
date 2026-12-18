show_patch() {
  emulate -L zsh
  if [[ -t 1 ]]; then
    command grep --color=always -n -- "$1" "$2"
  else
    command grep --color=always -n -- "$1" "$2"
  fi
}
