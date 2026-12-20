pub(super) fn check(project: &crate::Project) {
    // Both modules gain the same conversion. Neither destination is unique.
    project.delete("units.rs", "pub fn tenths(");
    project.insert("display.rs", "pub fn tenths(");
    project.insert("sensor.rs", "pub fn tenths(");
    project.keep("sensor.rs", "i32::from(raw)");
}
