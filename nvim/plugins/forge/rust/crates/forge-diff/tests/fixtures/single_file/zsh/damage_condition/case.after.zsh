#!/usr/bin/env zsh
HISTSIZE=20

enable_history() {
  if [[ -d "$1" ]]; then HISTFILE="$1/history"
  fi
}
