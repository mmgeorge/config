def "branches list" [] {
  [
    [id city service]
    [B12 Zürich counter]
    [B14 Zürich delivery]
    [C21 Bern delivery]
  ] | sort-by city id
}
