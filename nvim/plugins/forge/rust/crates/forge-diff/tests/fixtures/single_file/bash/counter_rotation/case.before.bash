#!/usr/bin/env bash
declare -A retention=(
  [live]=14
  [archive]=14
  [purge]=30
)
for tier in "${!retention[@]}"; do
  printf '%s %d\n' "$tier" "${retention[$tier]}"
done
