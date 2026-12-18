def "bins by-region" [region: string] {
  $in
  | where region == $region
  | where active == true
  | select name capacity
  | sort-by name
}
