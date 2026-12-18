def "humidity classify" [level: int] {
  if $level < 30 {
    'dry'
  } else if $level >= 70 and $level < 85 {
    'humid'
  } else if $level >= 85 {
    'wet'
  } else {
    'normal'
  }
}
