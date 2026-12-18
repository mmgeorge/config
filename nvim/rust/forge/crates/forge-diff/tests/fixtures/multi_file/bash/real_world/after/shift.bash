#!/usr/bin/env bash
set -euo pipefail

readonly here=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd -P)
source "$here/network.bash"
source "$here/observations.bash"

usage() {
  cat <<'HELP'
Usage: bash shift.bash [-e] [-s CODE] [summary|timeline|directory]
  -e         Include estimates in peak and threshold calculations
  -s CODE    Restrict the shift to one active station
  directory  Show all station thresholds and maintenance notices
HELP
}

main() {
  local selected='' include_estimates=0 option mode
  while getopts ':es:h' option; do
    case $option in
      e) include_estimates=1 ;;
      s) selected=${OPTARG^^} ;;
      h) usage; return 0 ;;
      *) usage >&2; return 2 ;;
    esac
  done
  shift "$((OPTIND - 1))"
  mode=${1:-summary}

  (( $# <= 1 )) || {
    usage >&2;
    return 2;
  }

  load_network "$here/../../json/integration/network.json"
  if [[ $mode == directory ]]; then
    print_directory
    return 0
  fi
  if [[ -n $selected ]]; then
    [[ $selected =~ ^[A-Z][A-Z0-9]+$ && ${enabled[$selected]-} == true ]] ||
      { desk_error "No active station $selected"; return 2; }
  fi

  read_observations < "$here/../../data/levels.csv"
  printf '%s · %s on %s\n' "$network_name" "$desk_team" "$desk_channel"
  case $mode in
    summary)
      print_summary
      ;;
    timeline)
      if (( ${#transitions[@]} )); then
        printf '%s\n' "${transitions[@]}"
      else
        printf 'No transitions\n'
      fi
      ;;
    *) usage >&2; return 2 ;;
  esac
}

main "$@"
