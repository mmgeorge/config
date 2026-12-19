#!/usr/bin/env bash
event_notice() {
  local venue=$1
  cat <<NOTICE
Venue: $venue
  Doors open at noon.
NOTICE
}
