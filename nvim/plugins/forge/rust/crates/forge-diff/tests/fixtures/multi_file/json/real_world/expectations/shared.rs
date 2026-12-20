pub(super) fn check(project: &crate::Project) {
    // The public station property stays levels. Only the definition and pointer change names.
    project.replace(
        "network.schema.json",
        r##""levels": { "$ref": "#/$defs/levels" }"##,
        r##""levels": { "$ref": "#/$defs/thresholds" }"##,
    );
    project.insert("network.schema.json", r##""thresholds": {"##);
    project.replace(
        "revisions.json",
        r##""flags/audit": "field desk""##,
        r##""review/audit": "field desk""##,
    );
    project.replace("revisions.json", "/labels/flags~1audit", "/labels/review~1audit");
    project.keep("revisions.json", r##""station": "BAY", "offset": 0.02"##);
}
