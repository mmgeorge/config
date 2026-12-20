use forge_provider_api::tool::ToolSemantics;
use forge_provider_runtime::tool_display::{ReadArguments, read_tool};

/// Keep the original path in tool semantics when shortening the display title.
#[test]
fn read_title_relativizes_windows_paths_without_changing_the_read() {
    for (workspace, path, expected) in [
        (
            r"C:\work\project",
            r"C:\work\project\src\money.ts",
            "Read src/money.ts",
        ),
        (r"D:\Config", r"\\?\d:\config\README.md", "Read README.md"),
    ] {
        let (title, semantics) = read_tool(
            "view",
            ReadArguments {
                path: Some(path),
                ..Default::default()
            },
            None,
            workspace,
        )
        .unwrap();
        assert_eq!(title.as_deref(), Some(expected));
        assert_eq!(
            semantics,
            ToolSemantics::Read {
                paths: vec![path.into()],
                directory: None
            }
        );
    }
}

/// A read outside the workspace keeps its absolute path, and other tools are not reads.
#[test]
fn read_title_keeps_paths_outside_the_workspace() {
    let (title, _) = read_tool(
        "read_file",
        ReadArguments {
            path: Some("C:/elsewhere/notes.md"),
            ..Default::default()
        },
        None,
        "C:/work/project",
    )
    .expect("read_file is a read tool");
    assert_eq!(title.as_deref(), Some("Read C:/elsewhere/notes.md"));
    let (title, _) = read_tool("view", ReadArguments::default(), None, "C:/work/project")
        .expect("view is a read tool");
    assert_eq!(title, None);
    assert!(
        read_tool(
            "grep",
            ReadArguments {
                path: Some("src"),
                ..Default::default()
            },
            None,
            "C:/work/project"
        )
        .is_none()
    );
}
