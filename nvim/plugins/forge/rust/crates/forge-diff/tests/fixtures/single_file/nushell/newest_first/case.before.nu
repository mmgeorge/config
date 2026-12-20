def "sensor recent" [limit: int = 20] {
  $in
  | where quality == 'ok'
  | sort-by sampled
  | first $limit
  | select sensor sampled value
}
