#!/usr/bin/env bash

append_station() {
  local -n roster=$1
  roster+=("$2")
}

declare -a stations=()
append_station stations BAY
printf '%s\n' "${stations[@]}"
