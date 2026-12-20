func nearest(to target: Int, in stops: [Int]) -> Int? {
    stops.min { abs($0 - target) < abs($1 - target) }
}

let summit = nearest(to: 500, in: [300, 510])
