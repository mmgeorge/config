#!/usr/bin/env zsh
emulate -L zsh

quality() {
  local -a fields
  fields=("${(@s:,:)1}")
  print -r -- "$fields[4]"
}
