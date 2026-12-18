def "branches list" [] {
  [
    [id city service]
    [B12 Zürich counter]
    [C21 Bern delivery]
  ] | sort-by city id
}
