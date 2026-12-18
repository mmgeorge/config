#!/usr/bin/env bash
for spool in "$@"; do
  printf 'checking %s\n' "$spool" >&2
  if ! test -r "$spool"; then
    printf 'unreadable %s\n' "$spool" >&2
    continue
  fi
  wc -l < "$spool"
done
