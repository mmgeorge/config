pub(super) fn check(project: &crate::Project) {
    // Journal reporting moves to stock. The renamed receipt still sums the same quantities.
    project.delete("bulletin.lisp", "(defun season-summary");
    project.insert("stock.lisp", "(defun season-summary");
    project.replace("bulletin.lisp", "(defun print-receipt", "(defun issue-receipt");
    project.replace("demo.lisp", "(print-receipt person", "(issue-receipt person");
    project.keep("bulletin.lisp", "sum quantity into total");
}
