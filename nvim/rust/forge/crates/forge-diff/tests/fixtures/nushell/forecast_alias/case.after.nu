def "forecast compact" [] {
  $in | each {|reading|
    {
      speed: $reading.wind.speed
      bearing: $reading.wind.bearing
      time: $reading.timestamp
    }
  }
}
