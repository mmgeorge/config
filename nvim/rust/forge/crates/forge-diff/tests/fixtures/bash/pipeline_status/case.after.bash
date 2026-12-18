#!/usr/bin/env bash
set -eu
set -o pipefail

normalize_names() {
  tr '[:upper:]' '[:lower:]' | sort -u
}
normalize_names < "$1"
