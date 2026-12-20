pub(super) fn check(project: &crate::Project) {
    // Similar cleanup operations alone do not establish a transfer.
    project.delete("pages.py", "return value.strip().lower()");
    project.insert("labels.py", "return value.strip().upper()");
    project.keep("pages.py", "def slug(title):");
    project.keep("labels.py", "return value.isalpha()");
}
