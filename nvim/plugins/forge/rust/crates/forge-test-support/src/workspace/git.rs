/// Copy nextest's committed seed for workflows that verify real worktree changes.
pub fn git_repository() -> tempfile::TempDir {
    let template = std::env::var_os("FORGE_TEST_GIT_TEMPLATE")
        .expect("run Git workflows with the nextest fixture-root setup script");
    let temporary = tempfile::tempdir().unwrap();
    copy_directory_tree(std::path::Path::new(&template), temporary.path());
    temporary
}

fn copy_directory_tree(source: &std::path::Path, destination: &std::path::Path) {
    for entry in std::fs::read_dir(source).unwrap() {
        let entry = entry.unwrap();
        let target = destination.join(entry.file_name());
        if entry.file_type().unwrap().is_dir() {
            std::fs::create_dir(&target).unwrap();
            copy_directory_tree(&entry.path(), &target);
        } else {
            std::fs::copy(entry.path(), &target).unwrap();
        }
    }
}
