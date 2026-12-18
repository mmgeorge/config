struct Match {
    let score: Int
    let round: Int
}

func standings(_ matches: [Match]) -> [Match] {
    var table = matches
    table.sort { $0.round < $1.round }
    table.sort { $0.score > $1.score }
    return table
}
