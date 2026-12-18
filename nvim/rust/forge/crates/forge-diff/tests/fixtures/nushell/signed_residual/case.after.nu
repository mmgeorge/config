def "meter compare" [reference: float] {
  $in | each {|sample|
    {
      observed: $sample.value
      error: ($sample.value - $reference | math abs)
    }
  }
}
