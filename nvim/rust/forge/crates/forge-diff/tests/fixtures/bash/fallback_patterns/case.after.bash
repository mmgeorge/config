#!/usr/bin/env bash
preview() {
  case "$1" in
    *.tar.gz) tar -tzf "$1" ;;
    *.gz) gzip -dc -- "$1" | head ;;
    *.zip) unzip -Z1 "$1" ;;
    *) head -- "$1" ;;
  esac
}
