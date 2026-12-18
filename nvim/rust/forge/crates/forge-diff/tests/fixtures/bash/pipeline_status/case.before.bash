#!/usr/bin/env bash
set -eu

normalize_names() {
  tr '[:upper:]' '[:lower:]' | sort -u
}
normalize_names < "$1"
