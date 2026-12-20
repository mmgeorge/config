# Keep the latest trend within one uninterrupted run of observations.
typeset -gA observed latest previous bands minima maxima gaps notes
typeset -ga calls

classify_height() {
  emulate -L zsh
  local -F 3 height=$2 low=$warning[$1] high=$critical[$1]
  if (( height >= high )); then
    REPLY=critical
  elif (( height >= low )); then
    REPLY=warning
  else
    REPLY=normal
  fi
}

record_call() {
  emulate -L zsh
  local code=$1 at=$2 band=$3 message=$4
  local before=${bands[$code]:-unknown}
  if [[ $before != "$band" ]]; then
    calls+=("$at  $code  $before → $band  $message")
    bands[$code]=$band
  fi
}

record_outage() {
  emulate -L zsh
  local code=$1 at=$2
  gaps[$code]=$(( ${gaps[$code]:-0} + 1 ))
  notes[$code]="Telemetry interrupted — awaiting sample"
  unset "previous[$code]" "latest[$code]"
  record_call "$code" "$at" offline "No signal"
}

extend_range() {
  emulate -L zsh
  local code=$1
  local -F 3 value=$2
  local -F 3 minimum=${minima[$code]:-$value} maximum=${maxima[$code]:-$value}
  minima[$code]=$(( value < minimum ? value : minimum ))
  maxima[$code]=$(( value > maximum ? value : maximum ))
}

record_level() {
  emulate -L zsh
  local code=$1 at=$2 quality=$4 REPLY
  local -F 3 value=$3
  if [[ -n ${latest[$code]-} ]]; then
    previous[$code]=$latest[$code]
  fi
  latest[$code]=$value
  extend_range "$code" "$value"
  notes[$code]=$quality

  classify_height "$code" "$value"
  record_call "$code" "$at" "$REPLY" "$value m · $quality"
}

read_soundings() {
  emulate -L zsh
  local header row code at height quality
  local -a fields
  local decimal='^[+-]?[0-9]+([.][0-9]+)?$'
  IFS= read -r header || return 1
  if [[ ${header%$'\r'} != 'code,observed_at,height,quality' ]]; then
    print -ru2 -- 'Unexpected station log header'
    return 1
  fi

  while IFS= read -r row || [[ -n $row ]]; do
    row=${row%$'\r'}
    [[ -n $row ]] || continue
    # The @ flag retains an empty third field when a gauge goes offline.
    fields=("${(@s:,:)row}")
    if (( ${#fields} != 4 )); then
      print -ru2 -- "Expected four columns · $row"
      return 1
    fi
    code=$fields[1]
    at=$fields[2]
    height=$fields[3]
    quality=$fields[4]
    if [[ -z ${names[$code]-} || $at < ${observed[$code]-} || $at == ${observed[$code]-} ]]; then
      print -ru2 -- "Unknown station or out-of-order reading · $row"
      return 1
    fi
    [[ -z ${paused[$code]-} ]] || continue
    observed[$code]=$at

    case $quality in
      offline)
        [[ -z $height ]] || { print -ru2 -- "Height during outage · $row"; return 1; }
        record_outage "$code" "$at"
        ;;
      measured|estimated)
        [[ $height =~ $decimal ]] || { print -ru2 -- "Invalid height · $row"; return 1; }
        record_level "$code" "$at" "$height" "$quality"
        ;;
      *) print -ru2 -- "Unexpected quality · $quality"; return 1 ;;
    esac
  done
  return 0
}
