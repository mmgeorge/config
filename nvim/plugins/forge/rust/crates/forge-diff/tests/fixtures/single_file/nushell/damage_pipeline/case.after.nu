def recent [samples: list<record>] {
  let count = 20
  let usable = ($samples | where active == true)
  $usable | last $count
}
