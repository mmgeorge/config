#!/usr/bin/env bash
print_crate() {
  local prefix="${2:-CR}"
  local serial="${1:-000}"
  printf '%s%s\n' "$prefix" "$serial"
}
print_crate 472 ''
