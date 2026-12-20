#!/usr/bin/env bash
preview() {
  case "$1" in
    *.gz) gzip -dc -- "$1" | head ;;
    *.tar.gz) tar -tzf "$1" ;;
    *.zip) unzip -Z1 "$1" ;;
    *) head -- "$1" ;;
  esac
}
