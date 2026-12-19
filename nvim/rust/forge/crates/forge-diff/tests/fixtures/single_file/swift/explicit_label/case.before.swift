func drive(from origin: Int, to destination: Int) -> Int {
    destination - origin
}

func drive(from origin: String, to destination: String) -> String {
    origin + " -> " + destination
}

let length = drive(from: 2, to: 7)
let route = drive(from: "Hill", to: "Lake")
