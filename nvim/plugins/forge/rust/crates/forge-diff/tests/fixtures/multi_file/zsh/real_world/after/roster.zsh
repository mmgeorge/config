# Station metadata is read once, then shared by the log and briefing functions.
typeset -ga roster
typeset -gA names warning critical instruments paused intervals
typeset -g network contact

load_roster() {
  emulate -L zsh
  local path_to_network=$1 header records row code name enabled service

  local -a fields

  header=$(jq -er '[.name, .contact.team, .contact.channel] | @tsv' "$path_to_network") ||
    return 1
  fields=("${(@ps:\t:)header}")

  network=$fields[1]
  contact="$fields[2] · $fields[3]"

  records=$(jq -er '
    .stations[] |
    [.code, .name, .levels.warning, .levels.critical, .interval,
     (.sensors | join(", ")), .enabled, (.maintenance // "-")] | @tsv
  ' "$path_to_network") || return 1

  for row in "${(@f)records}"; do
    fields=("${(@ps:\t:)row}")
    code=$fields[1]
    name=$fields[2]
    enabled=$fields[7]
    service=$fields[8]
    if [[ -z $code || -n ${names[$code]-} ]]; then
      print -ru2 -- "Empty or duplicate station code · $code"
      return 1
    fi

    roster+=("$code")
    names[$code]=$name
    warning[$code]=$fields[3]
    critical[$code]=$fields[4]
    intervals[$code]=$fields[5]
    instruments[$code]=$fields[6]
    [[ $enabled == true ]] || paused[$code]=$service
  done
}

station_heading() {
  emulate -L zsh
  local code=$1
  print -r -- "$code · $names[$code] · every $intervals[$code] min"
  print -r -- "  Sensors  $instruments[$code]"
}

maintenance_notes() {
  emulate -L zsh
  local code
  for code in "${(@ok)paused}"; do
    station_heading "$code"
    print -r -- "  Paused   $paused[$code]"
  done
}
