def "cards tag" [tag: string] {
  $in | each {|item|
    let labels = ([$tag] | append $item.tags | uniq)
    {item: $item.item tags: $labels}
  }
}
