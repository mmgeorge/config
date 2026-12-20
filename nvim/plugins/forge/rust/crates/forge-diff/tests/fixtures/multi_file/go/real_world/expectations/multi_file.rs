pub(super) fn check(project: &crate::Project) {
    project.moved("circulation/notices.go", "circulation/desk.go", "func (d *Desk) Drain() []Notice {");
}
