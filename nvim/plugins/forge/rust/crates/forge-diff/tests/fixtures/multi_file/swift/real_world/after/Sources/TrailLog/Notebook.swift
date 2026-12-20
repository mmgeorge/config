import Foundation

/// Each notebook owns an isolated collection of records.
public protocol Notebook: Actor {
    associatedtype Entry: Identifiable & Sendable where Entry.ID == UUID

    func entry(for id: UUID) throws -> Entry
    func entries() -> [Entry]
    func remove(_ id: UUID) throws
}

public extension Notebook where Entry == Route {
    /// Search names in memory when the trailhead has no signal.
    func search(_ phrase: String) -> [Route] {
        entries().filter { route in
            route.name.localizedCaseInsensitiveContains(phrase)
                || route.contains { $0.name.localizedCaseInsensitiveContains(phrase) }
        }
    }
}

/// Keep the file and in-memory routes in sync within a single notebook owner.
public actor FileNotebook: Notebook {
    public enum Failure: Error {
        case duplicate(UUID)
        case missing(UUID)
        case stale(expected: Int, current: Int)
    }

    public nonisolated let location: URL
    private var records: [UUID: Route]

    public init(location: URL) throws {
        self.location = location
        guard FileManager.default.fileExists(atPath: location.path) else {
            records = [:]
            return
        }

        let bytes = try Data(contentsOf: location)
        let routes = try JSONDecoder().decode([Route].self, from: bytes)
        var index: [UUID: Route] = [:]
        for route in routes {
            guard index.updateValue(route, forKey: route.id) == nil else {
                throw Failure.duplicate(route.id)
            }
        }
        records = index
    }

    public func entries() -> [Route] {
        records.values.sorted { left, right in
            if left.name == right.name {
                return left.id.uuidString < right.id.uuidString
            }
            return left.name < right.name
        }
    }

    public func entry(for id: UUID) throws -> Route {
        guard let route = records[id] else { throw Failure.missing(id) }
        return route
    }

    public func insert(_ route: Route) throws {
        guard records[route.id] == nil else { throw Failure.duplicate(route.id) }
        try commit { $0[route.id] = route }
    }

    /// Refuse an edit made against an earlier copy of the same route.
    @discardableResult
    public func update(_ id: UUID, revision: Int, changes: [Route.Change]) throws -> Route {
        var route = try entry(for: id)
        guard route.revision == revision else {
            throw Failure.stale(expected: revision, current: route.revision)
        }
        try route.apply(changes)
        try commit { $0[id] = route }
        return route
    }

    public func remove(_ id: UUID) throws {
        guard records[id] != nil else { throw Failure.missing(id) }
        try commit { $0[id] = nil }
    }

    /// Publish the next revision only after the atomic replacement succeeds.
    private func commit(_ edit: (inout [UUID: Route]) -> Void) throws {
        var next = records
        edit(&next)
        let encoder = JSONEncoder()
        encoder.outputFormatting = [.prettyPrinted, .sortedKeys]
        let routes = next.values.sorted { $0.id.uuidString < $1.id.uuidString }
        try encoder.encode(routes).write(to: location, options: .atomic)
        records = next
    }
}
