typeset -U path
path=(
  "$HOME/.local/bin"
  /usr/local/bin
  /usr/bin
  "${path[@]}"
)
