import Foundation

/// Combine headings, optional notes and repeated observations into a printable card.
@resultBuilder
public enum CardLines {
    public static func buildExpression(_ text: String) -> [String] { [text] }
    public static func buildBlock(_ sections: [String]...) -> [String] { sections.flatMap { $0 } }
    public static func buildOptional(_ section: [String]?) -> [String] { section ?? [] }
    public static func buildEither(first section: [String]) -> [String] { section }
    public static func buildEither(second section: [String]) -> [String] { section }
    public static func buildArray(_ sections: [[String]]) -> [String] { sections.flatMap { $0 } }
}

public extension Survey {
    /// Include shelter details only when the party plans to stay overnight.
    func fieldReport(overnight: Bool, contact: String? = nil) -> String {
        let card = ArchiveCard(survey: self, title: route.name)
        return card.render {
            if overnight {
                if shelters.isEmpty {
                    "No shelter recorded"
                } else {
                    "Overnight options"
                    for shelter in shelters {
                        "• \(shelter.name)"
                    }
                }
            }
            if let contact {
                "Ranger · \(contact)"
            }
            "Revision \(route.revision)"
        }
    }
}

/// Format a route summary for a notebook or a pocket printer.
open class FieldCard {
    public let survey: Survey
    public var title: String {
        didSet { title = title.trimmingCharacters(in: .whitespacesAndNewlines) }
    }

    public init(survey: Survey, title: String) {
        self.survey = survey
        self.title = title
    }

    public convenience init(route: Route) {
        self.init(survey: Survey(route: route), title: route.name)
    }

    open class var separator: String { " · " }

    open func line(for stop: Waypoint) -> String {
        [stop.name, "\(stop.elevation) m", stop.feature.description]
            .joined(separator: type(of: self).separator)
    }

    private var profileLine: String {
        let terrain = survey.terrain
        let distance = String(format: "%.2f km", terrain.kilometres)
        let profile = [distance, "↑\(terrain.ascent) m", "↓\(terrain.descent) m"]
        return profile.joined(separator: type(of: self).separator)
    }

    public final func render(@CardLines notes: () -> [String]) -> String {
        let heading = [title, profileLine]
        let itinerary = survey.route.map { line(for: $0) }
        return (heading + itinerary + notes()).joined(separator: "\n")
    }
}

/// Print the surveyor's unedited field spelling alongside the normalized label.
public final class ArchiveCard: FieldCard {
    public override class var separator: String { " | " }

    public override func line(for stop: Waypoint) -> String {
        let summary = super.line(for: stop)
        guard stop.$name != stop.name else { return summary }
        return "\(summary) [\(stop.$name)]"
    }
}
