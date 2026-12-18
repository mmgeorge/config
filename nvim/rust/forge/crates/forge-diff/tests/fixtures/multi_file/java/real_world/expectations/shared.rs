pub(super) fn check(project: &crate::Project) {
    // Both list callers follow the batch rename.
    // The method reference still prepares one visit.
    project.replace(
        "src/museum/visits/VisitorNotices.java",
        "prepare(List<Visit> visits)",
        "prepareBatch(List<Visit> visits)",
    );
    project.replace(
        "src/museum/visits/OpenDay.java",
        "notices.prepare(List.of(school, family, solo))",
        "notices.prepareBatch(List.of(school, family, solo))",
    );
    project.replace(
        "src/museum/visits/OpenDay.java",
        "notices.prepare(cancellation.promoted())",
        "notices.prepareBatch(cancellation.promoted())",
    );
    project.keep("src/museum/visits/VisitorNotices.java", "visits.stream().map(this::prepare)");
}
