pub(super) fn check(project: &crate::Project) {
    // The relocated extension and demo agree on the report name.
    // Shelter measurement changes independently of terrain.
    project.replace(
        "Sources/TrailLog/FieldCard.swift",
        "func card(overnight: Bool",
        "func fieldReport(overnight: Bool",
    );
    project.replace(
        "Sources/TrailDemo/TrailDemo.swift",
        "survey.card(overnight: true, contact: \"Anaïs\")",
        "survey.fieldReport(overnight: true, contact: \"Anaïs Noël\")",
    );
    project.replace(
        "Sources/TrailLog/Survey.swift",
        "route.measure(Overnight.self)",
        "route.measure(ShelterSurvey.self)",
    );
    project.keep("Sources/TrailLog/Survey.swift", "terrain = route.legs.measure(Terrain.self)");
}
