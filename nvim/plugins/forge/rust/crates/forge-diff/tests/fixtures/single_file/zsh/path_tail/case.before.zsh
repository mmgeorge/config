list_tracks() {
  emulate -L zsh
  local track
  for track in "$@"; do
    print -r -- "${track:t}"
    print -r -- "${track:h}"
  done
}
