#!/usr/bin/env bash
print_locations() {
  local directory=$1
  printf 'Log directory: %s\n' "$directory"
  printf 'Log file: %s\n' "$directory/" "events.log"
}
