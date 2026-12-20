pub(super) fn check(project: &crate::Project) {
    // Only the first kit inherits the new default.
    // The workshop's local toolkit already had this name.
    project.replace(
        "src/hire/Inventory.kt",
        "fun kit(code: String, name: String, rate: Money = Money(450))",
        "fun toolkit(code: String, name: String, rate: Money = Money(475))",
    );
    project.replace(
        "src/hire/Workshop.kt",
        " kit(\"TK-042\", \"Bicycle repair kit\")",
        " toolkit(\"TK-042\", \"Bicycle repair kit\")",
    );
    project.replace(
        "src/hire/Workshop.kt",
        "Ébéniste · carving kit\", Money(700)",
        "Ébéniste · coffret de gravure\", Money(750)",
    );
    project.keep("src/hire/Workshop.kt", "val toolkit = requireNotNull(inventory");
}
