import Foundation

/// A stored route can be incomplete while a party is still recording it.
public struct Route: Identifiable, Codable, Sendable {
    public let id: UUID
    @FieldLabel public var name: String
    public private(set) var stops: [Waypoint]
    public private(set) var revision: Int

    public enum Change: Sendable {
        case append(Waypoint)
        case rename(id: Waypoint.ID, name: String)
        case remove(Waypoint.ID)
        case reverse
    }

    public enum EditError: Error, Equatable {
        case duplicate(Waypoint.ID)
        case missing(Waypoint.ID)
        case emptyName
    }

    public init(id: UUID = UUID(), name: String) {
        self.id = id
        self.name = name
        stops = []
        revision = 0
    }

    /// Apply one edit and advance the revision only after validation succeeds.
    public mutating func apply(_ change: Change) throws {
        switch change {
        case .append(let stop):
            guard self[stop: stop.id] == nil else { throw EditError.duplicate(stop.id) }
            guard !stop.name.isEmpty else { throw EditError.emptyName }
            stops.append(stop)
        case let .rename(id, name):
            let index = try index(of: id)
            guard name.contains(where: { !$0.isWhitespace }) else { throw EditError.emptyName }
            stops[index].name = name
        case .remove(let id):
            let index = try index(of: id)
            stops.remove(at: index)
        case .reverse:
            stops.reverse()
        }
        revision += 1
    }

    /// Stage a group of changes so a missing stop leaves the original route intact.
    public mutating func apply<S: Sequence>(_ changes: S) throws where S.Element == Change {
        var next = self
        for change in changes {
            try next.apply(change)
        }
        self = next
    }

    private func index(of id: Waypoint.ID) throws -> Int {
        guard let index = stops.firstIndex(where: { $0.id == id }) else {
            throw EditError.missing(id)
        }
        return index
    }
}

extension Route: RandomAccessCollection {
    public typealias Index = Int

    public var startIndex: Index { stops.startIndex }
    public var endIndex: Index { stops.endIndex }

    public subscript(_ index: Index) -> Waypoint { stops[index] }

    public subscript(stop id: Waypoint.ID) -> Waypoint? {
        stops.first { $0.id == id }
    }
}

/// One directed leg between successive survey stops.
public struct Leg: Sendable {
    public let origin: Waypoint
    public let destination: Waypoint

    public var distance: Double {
        origin.position.distance(to: destination.position)
    }

    public var ascent: Int { max(0, destination.elevation - origin.elevation) }
    public var descent: Int { max(0, origin.elevation - destination.elevation) }
}

public extension Collection where Element == Waypoint {
    /// Preserve the walking direction, including on reversed route slices.
    var legs: [Leg] {
        zip(self, dropFirst()).map { first, second in
            Leg(origin: first, destination: second)
        }
    }

    /// Find the closest observation within a given radius in metres.
    func nearest(to point: Coordinate, within radius: Double) -> Waypoint? {
        lazy.map { stop in (stop, stop.position.distance(to: point)) }
            .filter { $0.1 <= radius }
            .min { $0.1 < $1.1 }?.0
    }
}
