#!/usr/bin/env zsh
emulate -L zsh
typeset -r base=${0:A:h}
source "$base/roster.zsh" || exit 1
source "$base/soundings.zsh" || exit 1

function usage {
  print -r -- 'Usage: zsh briefing.zsh [rounds|calls|maintenance|station CODE]'
}

trend() {
  emulate -L zsh
  local code=$1
  if [[ -z ${previous[$code]-} ]]; then
    REPLY='No adjacent sample'
    return
  fi

  local -F 3 delta=$(( latest[$code] - previous[$code] ))
  if (( delta >= 0.005 )); then
    REPLY="↑ +$delta m"
  elif (( delta <= -0.005 )); then
    REPLY="↓ $delta m"
  else
    REPLY='→ unchanged'
  fi
}

print_card() {
  emulate -L zsh
  local code=$1 REPLY
  station_heading "$code"
  if [[ -n ${paused[$code]-} ]]; then
    print -r -- "  Paused   $paused[$code]"
  elif [[ -z ${observed[$code]-} ]]; then
    print -r -- '  No transmissions yet'
  else
    print -r -- "  Latest   $observed[$code] · $bands[$code] · $notes[$code]"
    if [[ -n ${latest[$code]-} ]]; then
      trend "$code"
      print -r -- "  Height   $latest[$code] m  $REPLY"
    fi
    if [[ -n ${maxima[$code]-} ]]; then
      printf '  Range    %.3f–%.3f m\n' "$minima[$code]" "$maxima[$code]"
    fi
    print -r -- "  Outages  ${gaps[$code]:-0}"
  fi
}

rounds() {
  emulate -L zsh
  local code band
  local -a priority=(critical offline warning unknown normal)
  for band in $priority; do
    for code in $roster; do
      [[ -z ${paused[$code]-} ]] || continue
      [[ ${bands[$code]:-unknown} == "$band" ]] || continue
      print_card "$code"
    done
  done
}

briefing() {
  emulate -L zsh
  local mode=${1:-rounds} code=${2:-}
  case $mode in
    -h|--help) usage; return 0 ;;
    station) (( $# == 2 )) || { usage >&2; return 2; } ;;
    rounds|calls|maintenance) (( $# <= 1 )) || { usage >&2; return 2; } ;;
    *) usage >&2; return 2 ;;
  esac

  load_roster "$base/../../json/integration/network.json" || return 1
  print -r -- "$network · $contact"
  if [[ $mode == maintenance ]]; then
    maintenance_notes
    return
  fi

  read_soundings < "$base/../../data/levels.csv" || return 1
  case $mode in
    station)
      code=${(U)code}
      if [[ -z ${names[$code]-} ]]; then
        print -ru2 -- "Unknown gauge $code"
        return 2
      fi
      print_card "$code"
      ;;
    rounds) rounds ;;
    calls)
      if (( ${#calls} )); then
        print -rl -- "${(@o)calls}"
      else
        print -r -- 'No band changes'
      fi
      ;;
  esac
}

briefing "$@"
