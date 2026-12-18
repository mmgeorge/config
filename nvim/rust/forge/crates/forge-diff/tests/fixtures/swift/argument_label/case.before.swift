func nearest(to point: Int, in stops: [Int]) -> Int? {
    stops.min { abs($0 - point) < abs($1 - point) }
}

let summit = nearest(to: 500, in: [300, 510])
