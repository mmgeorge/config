# A measured-only shift treats estimates as missing evidence and retains the last known state.
declare -A last_seen=() last_state=() highest=() highest_at=()
declare -A measurements=() estimates=() outages=()
declare -a transitions=()

record_transition() {
  local code=$1 at=$2 state=$3 detail=$4
  local prior=${last_state[$code]:-unknown} message
  [[ $state != "$prior" ]] || return 0
  printf -v message '%s  %s  %s → %s  %s' "$at" "$code" "$prior" "$state" "$detail"
  transitions+=("$message")
  last_state[$code]=$state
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

record_height() {
  local code=$1 at=$2 value=$3 quality=$4
  local state=normal
  if (( value >= critical_mm[$code] )); then
    state=flood
  elif (( value >= warning_mm[$code] )); then
    state=watch
  fi

  if [[ ! -v highest[$code] ]] || (( value >= highest[$code] )); then
    highest[$code]=$value
    highest_at[$code]=$at
  fi
  record_transition "$code" "$at" "$state" "$(render_metres "$value") · $quality"
}

observe() {
  local code=$1 at=$2 height=$3 quality=$4 value
  [[ $code =~ ^[A-Z][A-Z0-9]+$ && -v station_name[$code] ]] ||
    { desk_error "Unknown station $code"; return 1; }
  [[ ${enabled[$code]} == true ]] || return 0
  [[ -z $selected || $code == "$selected" ]] || return 0

  local timestamp='^[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2}Z$'
  [[ $at =~ $timestamp && $at > ${last_seen[$code]-} ]] ||
    { desk_error "Unexpected timestamp $at for $code"; return 1; }
  last_seen[$code]=$at

  case $quality in
    offline)
      [[ -z $height ]] || { desk_error "Offline station $code reported a height"; return 1; }
      outages[$code]=$((${outages[$code]:-0} + 1))
      record_transition "$code" "$at" offline "Check telemetry 📡"
      return 0
      ;;
    estimated)
      estimates[$code]=$((${estimates[$code]:-0} + 1))
      (( include_estimates )) || return 0
      ;;
    measured)
      measurements[$code]=$((${measurements[$code]:-0} + 1))
      ;;
    *) desk_error "Unknown quality $quality"; return 1 ;;
  esac

  parse_height "$height" value || { desk_error "Invalid height at $code · $at"; return 1; }
  record_height "$code" "$at" "$value" "$quality"
}

# levels.csv contains four unquoted fields. Preserve the empty offline height.
read_observations() {
  local header row code at height quality
  IFS= read -r header || { desk_error "Empty readings file"; return 1; }
  [[ ${header%$'\r'} == code,observed_at,height,quality ]] ||
    { desk_error "Unexpected readings header"; return 1; }

  while IFS= read -r row || [[ -n $row ]]; do
    row=${row%$'\r'}
    [[ -n $row ]] || continue
    IFS=, read -r code at height quality <<< "$row"
    observe "$code" "$at" "$height" "$quality" || return 1
  done
}

print_summary() {
  local code peak
  for code in "${station_order[@]}"; do
    [[ ${enabled[$code]} == true ]] || continue
    [[ -z $selected || $code == "$selected" ]] || continue

    peak='No eligible reading'
    if [[ -v highest[$code] ]]; then
      peak="$(render_metres "${highest[$code]}") at ${highest_at[$code]}"
    fi
    printf '%s  %s · %s\n' "$code" "${station_name[$code]}" "${last_state[$code]:-unknown}"
    printf '  Latest peak %s\n' "$peak"
    printf '  Measured %d · estimated %d · offline %d\n' \
      "${measurements[$code]:-0}" "${estimates[$code]:-0}" "${outages[$code]:-0}"
  done
}
