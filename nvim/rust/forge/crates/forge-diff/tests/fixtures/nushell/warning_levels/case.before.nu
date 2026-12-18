def "humidity classify" [level: int] {
  if $level < 30 {
    'dry'
  } else if $level >= 65 and $level < 80 {
    'humid'
  } else if $level >= 80 {
    'wet'
  } else {
    'normal'
  }
}
