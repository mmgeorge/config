import Foundation
import TrailLog

@main
struct TrailDemo {
    enum ImportFailure: Error {
        case invalidCoordinate(String)
    }

    static func main() async throws {
        let directory = FileManager.default.temporaryDirectory.appendingPathComponent(UUID().uuidString)
        try FileManager.default.createDirectory(at: directory, withIntermediateDirectories: true)
        defer { try? FileManager.default.removeItem(at: directory) }

        let url = directory.appendingPathComponent("walks.json")
        let notebook = try FileNotebook(location: url)
        let ridge = try ridgeWalk()
        try await notebook.insert(ridge)
        let returnWalk = try returnTrip(along: ridge)
        try await notebook.insert(returnWalk)

        if let last = ridge.last {
            try await notebook.update(ridge.id, revision: ridge.revision, changes: [
                .rename(id: last.id, name: "Refuge du Col"),
            ])

            do {
                try await notebook.update(ridge.id, revision: ridge.revision, changes: [.reverse])
            } catch FileNotebook.Failure.stale(let expected, let current) {
                print("Map changed from revision \(expected) to \(current). Reloading.")
            }
        }

        let reopened = try FileNotebook(location: url)
        async let routes = Survey.collect(from: reopened)
        async let matches = reopened.search("Refuge")
        let (surveys, found) = try await (routes, matches)
        for survey in surveys {
            print(survey.card(overnight: true, contact: "Anaïs"))
        }
        print("Routes with a refuge: \(found.map(\.name).joined(separator: ", "))")
    }

    private static func ridgeWalk() throws -> Route {
        var route = Route(name: "Crête de l’Aigle")

        func stop(
            _ name: String,
            _ latitude: Double,
            _ longitude: Double,
            _ elevation: Int,
            _ feature: Waypoint.Feature
        ) throws -> Waypoint {
            guard let position = Coordinate(latitude: latitude, longitude: longitude) else {
                throw ImportFailure.invalidCoordinate(name)
            }
            return Waypoint(name: name, position: position, elevation: elevation, feature: feature)
        }

        let changes: [Route.Change] = [
            .append(try stop("Pont du Sud", 45.902, 6.858, 1120, .junction(sign: "Crête"))),
            .append(try stop("Source   fraîche", 45.912, 6.869, 1285, .water(flow: .steady))),
            .append(try stop("Belvédère", 45.925, 6.878, 1618, .lookout)),
            .append(try stop("Col", 45.932, 6.883, 1532, .shelter(beds: 6))),
        ]
        try route.apply(changes)
        if let start = route.first, let sign = route.nearest(to: start.position, within: 25) {
            print("Start near \(sign.name)")
        }
        return route
    }

    private static func returnTrip(along route: Route) throws -> Route {
        var home = Route(name: "Retour au pont")
        try home.apply(route.reversed().map(Route.Change.append))
        return home
    }
}
