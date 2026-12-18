list_tracks() {
  emulate -L zsh
  local track
  for track in "$@"; do
    print -r -- "${track:t:r}"
    print -r -- "${track:h}"
  done
}
