pub(super) fn check(project: &crate::Project) {
    // Both stages use the renamed marker field. The scalar lookup remains separate from highlighting.
    project.replace("soundings.vert", "marker.altitude = level;", "marker.waterLevel = level;");
    project.replace(
        "soundings.frag",
        "lookup(marker.altitude, marker.id)",
        "highlight(marker.waterLevel, marker.id)",
    );
    project.replace(
        "soundings.frag",
        "vec3 lookup(float height, uint id) {",
        "vec3 highlight(float height, uint id) {",
    );
    project.keep("soundings.frag", "vec3 tint = lookup(height);");
}
