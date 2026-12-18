#!/usr/bin/env bash

append_station() {
  local -n output=$1
  output+=("$2")
}

declare -a stations=()
append_station stations BAY
printf '%s\n' "${stations[@]}"
