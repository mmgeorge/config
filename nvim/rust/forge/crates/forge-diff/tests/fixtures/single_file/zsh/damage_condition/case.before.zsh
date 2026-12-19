#!/usr/bin/env zsh
HISTSIZE=10

enable_history() {
  if [[ -d "$1" ]]; HISTFILE="$1/history"
  fi
}
