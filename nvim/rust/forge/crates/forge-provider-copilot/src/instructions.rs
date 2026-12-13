/// Parse only Copilot runtime instruction-discovery framing, never model-authored prose.
pub(crate) fn copilot_discovery_paths(content: &str) -> Vec<String> {
    content
        .split("<system_reminder>\n")
        .skip(1)
        .filter_map(|block| {
            let header = block.strip_prefix("Custom instructions from ")?;
            let (path, _) = header.split_once(". Apply these to any code you write here:\n")?;
            (!path.trim().is_empty() && !path.contains(['\n', '\r'])).then(|| path.to_owned())
        })
        .collect()
}

/// Preserve imported source paths carried inside a Copilot startup source's expanded body.
pub(crate) fn copilot_imports(content: &str) -> Vec<String> {
    content
        .split("<imported_custom_instruction source=\"")
        .skip(1)
        .filter_map(|block| block.split_once("\">\n").map(|(path, _)| path.to_owned()))
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Only runtime instruction-discovery framing contributes file paths.
    #[test]
    fn copilot_framing_identifies_discovered_and_imported_files() {
        assert!(copilot_discovery_paths("The model says it read AGENTS.md").is_empty());
        let message = "\n<system_reminder>\nCustom instructions from nested/AGENTS.md. Apply these to any code you write here:\n\nRules\n</system_reminder>";
        assert_eq!(copilot_discovery_paths(message), ["nested/AGENTS.md"]);
        assert_eq!(
            copilot_imports(
                "<imported_custom_instruction source=\"/fixture/imported.md\">\nRules\n</imported_custom_instruction>"
            ),
            ["/fixture/imported.md"]
        );
    }
}
