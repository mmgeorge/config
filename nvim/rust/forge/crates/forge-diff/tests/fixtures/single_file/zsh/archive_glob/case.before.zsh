#!/usr/bin/env zsh
list_logs() {
  local directory=$1
  print -rl -- "$directory"/*.log(N)
  print -rl -- "$directory"/ *.log.gz(N)
}
