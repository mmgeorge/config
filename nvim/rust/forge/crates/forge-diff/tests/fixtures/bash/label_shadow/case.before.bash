#!/usr/bin/env bash
label=archive
render_box() {
  local label=$1
  printf 'label=%s\n' "$label"
}
render_box "incoming"
printf 'group=%s\n' "$label"
