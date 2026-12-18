def "bins by-region" [region: string] {
  $in
  | where region == $region
  | select name capacity
  | sort-by name
}
