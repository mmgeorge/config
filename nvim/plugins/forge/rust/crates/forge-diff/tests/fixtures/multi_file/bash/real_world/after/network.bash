# Network lookup for the shift desk. Requires Bash 5 and jq.
declare -a station_order=()
declare -A station_name=() warning_mm=() critical_mm=() enabled=() maintenance=()
declare network_name desk_team desk_channel

function desk_error {
  printf 'Night desk ⚓ · %s\n' "$*" >&2
  return 1
}

check_limits() {
  local code=$1 warning=$2 critical=$3
  [[ $warning =~ ^[0-9]+$ && $critical =~ ^[0-9]+$ ]] && (( warning < critical )) ||
    { desk_error "Invalid thresholds at $code"; return 1; }
}

load_network() {
  local path=$1 metadata rows code name warning critical active note
  metadata=$(jq -er '[.name, .contact.team, .contact.channel] | @tsv' "$path") ||
    { desk_error "Cannot read $path"; return 1; }
  IFS=$'\t' read -r network_name desk_team desk_channel <<< "$metadata"

  # Convert policy values once. Every observation then compares integer millimetres.
  rows=$(jq -er '
    .stations[] |
    [.code, .name, (.levels.warning * 1000 | round),
      (.levels.critical * 1000 | round), .enabled, (.maintenance // "-")] |
    @tsv
  ' "$path") || { desk_error "No station definitions in $path"; return 1; }

  while IFS=$'\t' read -r code name warning critical active note; do
    [[ $code =~ ^[A-Z][A-Z0-9]+$ ]] ||
      { desk_error "Invalid station code $code"; return 1; }
    [[ ! -v station_name[$code] ]] ||
      { desk_error "Duplicate station $code"; return 1; }
    check_limits "$code" "$warning" "$critical" || return 1

    station_order+=("$code")
    station_name[$code]=$name
    warning_mm[$code]=$warning
    critical_mm[$code]=$critical
    enabled[$code]=$active
    maintenance[$code]=$note
  done <<< "$rows"
}

render_metres() {
  local value=$1 sign=''
  if (( value < 0 )); then
    sign=-
    value=$((-value))
  fi
  printf '%s%d.%03d m' "$sign" "$((value / 1000))" "$((value % 1000))"
}

print_directory() {
  local code
  for code in "${station_order[@]}"; do
    if [[ ${enabled[$code]} == true ]]; then
      printf '%s  %s · watch %s · flood %s\n' "$code" "${station_name[$code]}" \
        "$(render_metres "${warning_mm[$code]}")" "$(render_metres "${critical_mm[$code]}")"
    else
      printf '%s  %s · paused · %s\n' "$code" "${station_name[$code]}" "${maintenance[$code]}"
    fi
  done
}
