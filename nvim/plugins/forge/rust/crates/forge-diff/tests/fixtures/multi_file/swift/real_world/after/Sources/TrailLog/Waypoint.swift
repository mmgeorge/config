import Foundation

/// Keep the original field spelling for export and a compact label for printed maps.
@propertyWrapper
public struct FieldLabel: Codable, Hashable, Sendable {
    private var original: String

    public init(wrappedValue: String) {
        original = wrappedValue
    }

    public var wrappedValue: String {
        get { original.split(whereSeparator: { $0.isWhitespace }).joined(separator: " ") }
        set { original = newValue }
    }

    public var projectedValue: String { original }

    public init(from decoder: Decoder) throws {
        let container = try decoder.singleValueContainer()
        original = try container.decode(String.self)
    }

    public func encode(to encoder: Encoder) throws {
        var container = encoder.singleValueContainer()
        try container.encode(original)
    }
}

/// Describe a point on the route, including the field observations taken there.
public struct Waypoint: Identifiable, Hashable, Codable, Sendable {
    public enum Feature: Hashable, Codable, Sendable {
        case junction(sign: String)
        case water(flow: Flow)
        case lookout
        case shelter(beds: Int)

        public enum Flow: String, CaseIterable, Codable, Sendable {
            case dry
            case trickle
            case steady
        }
    }

    public let id: UUID
    @FieldLabel public var name: String
    public let position: Coordinate
    public let elevation: Int
    public let feature: Feature

    public init(
        id: UUID = UUID(),
        name: String,
        position: Coordinate,
        elevation: Int,
        feature: Feature
    ) {
        self.id = id
        self.name = name
        self.position = position
        self.elevation = elevation
        self.feature = feature
    }
}

/// Coordinates use decimal degrees. Both construction paths reject invalid GPS fixes.
public struct Coordinate: Hashable, Codable, Sendable {
    public let latitude: Double
    public let longitude: Double

    private enum CodingKeys: String, CodingKey {
        case latitude = "lat"
        case longitude = "lon"
    }

    public init?(latitude: Double, longitude: Double) {
        guard (-90...90).contains(latitude), (-180...180).contains(longitude) else {
            return nil
        }
        self.latitude = latitude
        self.longitude = longitude
    }

    public init(from decoder: Decoder) throws {
        let values = try decoder.container(keyedBy: CodingKeys.self)
        let latitude = try values.decode(Double.self, forKey: .latitude)
        let longitude = try values.decode(Double.self, forKey: .longitude)
        guard let fix = Self(latitude: latitude, longitude: longitude) else {
            throw DecodingError.dataCorrupted(.init(
                codingPath: decoder.codingPath,
                debugDescription: "GPS fix outside coordinate bounds"
            ))
        }
        self = fix
    }

    /// Estimate horizontal distance in metres using a spherical Earth.
    public func distance(to other: Self) -> Double {
        let radians = Double.pi / 180
        let north = (other.latitude - latitude) * radians
        let east = (other.longitude - longitude) * radians
        let latitudeFactor = cos(latitude * radians) * cos(other.latitude * radians)
        let a = pow(sin(north / 2), 2) + latitudeFactor * pow(sin(east / 2), 2)
        let arc = 2 * atan2(sqrt(max(0, a)), sqrt(max(0, 1 - a)))
        return 6_371_000 * arc
    }
}

extension Waypoint.Feature: CustomStringConvertible {
    public var description: String {
        switch self {
        case .junction(let sign):
            return "Junction → \(sign)"
        case .water(flow: .dry):
            return "Dry spring"
        case .water(let flow):
            return "Spring · \(flow.rawValue)"
        case .lookout:
            return "Lookout"
        case .shelter(let beds) where beds == 1:
            return "Shelter · 1 bed"
        case .shelter(let beds):
            return "Shelter · \(beds) beds"
        }
    }
}
