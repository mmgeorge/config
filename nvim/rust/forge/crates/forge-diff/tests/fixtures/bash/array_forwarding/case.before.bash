#!/usr/bin/env bash
show_entries() {
  local -a names=("$@")
  printf 'Selected: %s\n' "${names[*]}"
  printf ' - %s\n' "${names[*]}"
}
show_entries "blue oak" "wild rose"
