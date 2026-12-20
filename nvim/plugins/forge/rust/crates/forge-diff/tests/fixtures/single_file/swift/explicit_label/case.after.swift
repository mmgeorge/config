func drive(from origin: Int, until destination: Int) -> Int {
    destination - origin
}

func drive(from origin: String, to destination: String) -> String {
    origin + " -> " + destination
}

let length = drive(from: 2, until: 7)
let route = drive(from: "Hill", to: "Lake")
