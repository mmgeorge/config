func labels(_ initial: Int) -> (String, String) {
    var number = initial
    let printed = { "Ticket \(number)" }
    let live = { "Ticket \(number)" }
    number += 1
    return (printed(), live())
}
