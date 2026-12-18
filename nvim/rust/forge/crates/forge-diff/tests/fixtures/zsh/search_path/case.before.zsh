typeset -U path
path=(
  /usr/local/bin
  "$HOME/.local/bin"
  /usr/bin
  "${path[@]}"
)
