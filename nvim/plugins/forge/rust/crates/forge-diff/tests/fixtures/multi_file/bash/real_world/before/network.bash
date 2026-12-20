# Network lookup for the shift desk. Requires Bash 5 and jq.
declare -a station_order=()
declare -A station_name=() warning_mm=() critical_mm=() enabled=() maintenance=()
declare network_name desk_team desk_channel

function desk_error {
  printf 'Shift desk · %s\n' "$*" >&2
  return 1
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
    [[ $warning =~ ^[0-9]+$ && $critical =~ ^[0-9]+$ ]] && (( warning < critical )) ||
      { desk_error "Invalid thresholds at $code"; return 1; }

    station_order+=("$code")
    station_name[$code]=$name
    warning_mm[$code]=$warning
    critical_mm[$code]=$critical
    enabled[$code]=$active
    maintenance[$code]=$note
  done <<< "$rows"
}

# Accept signed readings with up to three decimal places. Leading zeros are decimal.
parse_height() {
  local input=$1
  local -n destination=$2
  local pattern='^([+-]?)([0-9]+)([.]([0-9]{1,3}))?$'
  [[ $input =~ $pattern ]] || return 1

  local sign=${BASH_REMATCH[1]} whole=${BASH_REMATCH[2]}
  local fraction=${BASH_REMATCH[4]-}000
  destination=$((10#$whole * 1000 + 10#${fraction:0:3}))
  if [[ $sign == - ]]; then
    destination=$((-destination))
  fi
}

format_height() {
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
        "$(format_height "${warning_mm[$code]}")" "$(format_height "${critical_mm[$code]}")"
    else
      printf '%s  %s · paused · %s\n' "$code" "${station_name[$code]}" "${maintenance[$code]}"
    fi
  done
}
