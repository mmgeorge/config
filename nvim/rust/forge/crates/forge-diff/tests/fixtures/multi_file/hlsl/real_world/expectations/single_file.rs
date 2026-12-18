pub(super) fn check(project: &crate::Project) {
    project.delete("Surface.hlsli", "Tile combine(Tile left, Tile right)");
    project.insert("Reduce.hlsl", "Tile combine(Tile left, Tile right)");
}
