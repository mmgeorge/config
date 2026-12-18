pub(super) fn check(project: &crate::Project) {
    // The event path and drill use Publish.
    // Delivery moves behind a helper while counting stays in the loop.
    project.replace(
        "Dispatch.cs",
        "public int Send(Bulletin bulletin)",
        "public int Publish(Bulletin bulletin)",
    );
    project.replace(
        "Dispatch.cs",
        "Send(new LevelChange(station, alert))",
        "Publish(new LevelChange(station, alert))",
    );
    project.replace("Drill.cs", "dispatch.Send(notice)", "dispatch.Publish(notice)");
    project.insert("Dispatch.cs", "Deliver(code, channel, render(bulletin))");
    project.keep("Dispatch.cs", "sent++");
}
