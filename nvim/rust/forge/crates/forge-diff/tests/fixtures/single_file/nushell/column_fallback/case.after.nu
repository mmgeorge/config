def "shelves summarize" [] {
  $in
  | default 'unassigned' location
  | group-by location
  | transpose location entries
  | each {|row| {location: $row.location count: ($row.entries | length)} }
}
