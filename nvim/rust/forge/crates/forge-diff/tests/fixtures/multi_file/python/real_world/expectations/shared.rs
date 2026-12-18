pub(super) fn check(project: &crate::Project) {
    // Review changes its iterator name. Each entry still exposes the boolean property.
    project.replace("acoustics/pipeline.py", "def accepted(self) -> Iterator", "def approved_events(self) -> Iterator");
    project.insert("acoustics/pipeline.py", "yield from (entry.event for entry in self.entries if entry.accepted)");
    project.keep("acoustics/pipeline.py", "def accepted(self) -> bool:");
    project.replace("acoustics/__main__.py", "table.render(value.accepted())", "table.render(value.approved_events())");
    project.replace("acoustics/export.py", r#"@column("Coordinates")"#, r#"@column("Latitude, longitude")"#);
}
