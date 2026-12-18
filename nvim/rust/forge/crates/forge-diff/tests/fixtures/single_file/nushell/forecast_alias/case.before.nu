def "forecast compact" [] {
  $in | each {|reading|
    {
      wind: $reading.wind.speed
      bearing: $reading.wind.bearing
      time: $reading.timestamp
    }
  }
}
