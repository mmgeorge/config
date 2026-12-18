def "authors distinct" [] {
  $in
  | lines
  | uniq
  | str trim
  | where {|name| $name != ''}
  | sort
}
