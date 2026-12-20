def "authors distinct" [] {
  $in
  | lines
  | str trim
  | uniq
  | where {|name| $name != ''}
  | sort
}
