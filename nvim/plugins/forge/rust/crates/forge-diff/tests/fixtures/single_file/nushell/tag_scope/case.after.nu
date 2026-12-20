def "cards tag" [tag: string] {
  $in | each {|card|
    let labels = ([$tag] | append $card.tags | uniq)
    {item: $card.item tags: $labels}
  }
}
