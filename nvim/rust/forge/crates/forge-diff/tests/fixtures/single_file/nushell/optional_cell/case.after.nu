def directory [contacts: list<record>] {
  $contacts | each { |person|
    let name = $person.name
    let extension = ($person.extension? | default "—")
    $"($name) · ($extension)"
  }
}
