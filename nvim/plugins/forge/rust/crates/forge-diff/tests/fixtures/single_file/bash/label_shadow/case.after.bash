#!/usr/bin/env bash
label=archive
render_box() {
  local caption=$1
  printf 'label=%s\n' "$caption"
}
render_box "incoming"
printf 'group=%s\n' "$label"
