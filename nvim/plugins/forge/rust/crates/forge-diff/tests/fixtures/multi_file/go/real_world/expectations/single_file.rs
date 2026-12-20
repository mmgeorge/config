pub(super) fn check(project: &crate::Project) {
    project.delete("circulation/notices.go", "func (d *Desk) Drain() []Notice {");
    project.insert("circulation/desk.go", "func (d *Desk) Drain() []Notice {");
}
