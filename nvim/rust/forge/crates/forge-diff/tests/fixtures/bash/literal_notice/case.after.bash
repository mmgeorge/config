#!/usr/bin/env bash
write_notice() {
  local account=$1
  printf 'Queue: %s\n' "$account"
  cat <<'MESSAGE'
Please sign in as $recipient to renew your pass.
Your current pass will expire at midnight.
MESSAGE
}
