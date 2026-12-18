def "shelves summarize" [] {
  $in
  | group-by location
  | transpose location entries
  | each {|row| {location: $row.location count: ($row.entries | length)} }
}
