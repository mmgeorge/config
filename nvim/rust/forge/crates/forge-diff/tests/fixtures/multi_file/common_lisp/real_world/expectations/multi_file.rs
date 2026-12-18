pub(super) fn check(project: &crate::Project) {
    project.moved("bulletin.lisp", "stock.lisp", "(defun season-summary (&optional (library (active-desk)))");
}
