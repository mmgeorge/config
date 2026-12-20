def recent [samples: list<record>] {
  let count = 10
  let usable = ($samples | where active == true
  $usable | last $count
}
