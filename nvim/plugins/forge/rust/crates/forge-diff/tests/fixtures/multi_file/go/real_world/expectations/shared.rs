pub(super) fn check(project: &crate::Project) {
    // Drain changes files while the log writer keeps its call.
    // Renewal still treats equality as overdue.
    project.delete("circulation/notices.go", "func (d *Desk) Drain() []Notice");
    project.insert("circulation/desk.go", "func (d *Desk) Drain() []Notice");
    project.delete("circulation/types.go", "func (loan Loan) Overdue(now time.Time)");
    project.replace("circulation/desk.go", "if loan.Overdue(now)", "if !now.Before(loan.Due)");
    project.keep("cmd/desk/main.go", "out, desk.Drain(), filters...");
    project.keep("circulation/types.go", "func (hold Hold) Expired(now time.Time)");
}
