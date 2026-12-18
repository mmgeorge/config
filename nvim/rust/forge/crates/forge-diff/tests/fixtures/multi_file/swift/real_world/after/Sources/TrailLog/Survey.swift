import Foundation

/// A metric specifies both its unit of work and the type of its accumulated result.
public protocol Metric {
    associatedtype Sample
    associatedtype Total
    static var initial: Total { get }
    static func include(_ sample: Sample, in total: inout Total)
}

public extension Sequence {
    /// Fold the sequence without storing an intermediate list of measurements.
    func measure<M: Metric>(_ metric: M.Type) -> M.Total where M.Sample == Element {
        reduce(into: M.initial) { total, sample in
            M.include(sample, in: &total)
        }
    }
}

public enum ShelterSurvey: Metric {
    public static var initial: [Waypoint] { [] }

    public static func include(_ sample: Waypoint, in total: inout [Waypoint]) {
        guard case .shelter(let beds) = sample.feature, beds > 0 else { return }
        total.append(sample)
    }
}

public enum Terrain: Metric {
    public struct Total: Sendable {
        public fileprivate(set) var metres = 0.0
        public fileprivate(set) var ascent = 0
        public fileprivate(set) var descent = 0

        public var kilometres: Double { metres / 1_000 }
    }

    public static var initial: Total { Total() }

    public static func include(_ sample: Leg, in total: inout Total) {
        total.metres += sample.distance
        total.ascent += sample.ascent
        total.descent += sample.descent
    }
}

/// Survey results retain the revision used for analysis even after another edit.
public struct Survey: Sendable {
    public let route: Route
    public let terrain: Terrain.Total
    public let shelters: [Waypoint]

    public init(route: Route) {
        self.route = route
        terrain = route.legs.measure(Terrain.self)
        shelters = route.measure(ShelterSurvey.self)
    }

    /// Analyse independent snapshots concurrently and restore notebook order.
    public static func collect<N: Notebook>(
        from notebook: N
    ) async throws -> [Self] where N.Entry == Route {
        let snapshots = await notebook.entries()
        return try await withThrowingTaskGroup(of: (Int, Survey).self) { group in
            for (offset, route) in snapshots.enumerated() {
                group.addTask {
                    try Task.checkCancellation()
                    return (offset, Survey(route: route))
                }
            }

            var completed: [(Int, Survey)] = []
            for try await item in group {
                completed.append(item)
            }
            return completed.sorted { $0.0 < $1.0 }.map { $0.1 }
        }
    }
}
