#!/usr/bin/env bash
batch=20

list_names() {
  for name in "$@"; do printf '%s\n' "$name"
  done
}
