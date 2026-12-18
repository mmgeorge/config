#!/usr/bin/env bash
inspect_images() {
  local photo
  for photo in "$@"; do
    [[ -f "$photo" ]] || continue
    identify -format '%wx%h\n' "$photo"
  done
}
