def "sensor recent" [limit: int = 20] {
  $in
  | where quality == 'ok'
  | sort-by --reverse sampled
  | first $limit
  | select sensor sampled value
}
