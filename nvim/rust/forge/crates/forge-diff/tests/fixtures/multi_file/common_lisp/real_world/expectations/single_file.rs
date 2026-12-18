pub(super) fn check(project: &crate::Project) {
    project.delete("bulletin.lisp", "(defun season-summary (&optional (library (active-desk)))");
    project.insert("stock.lisp", "(defun season-summary (&optional (library (active-desk)))");
}
