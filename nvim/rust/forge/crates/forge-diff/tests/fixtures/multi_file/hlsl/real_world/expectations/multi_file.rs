pub(super) fn check(project: &crate::Project) {
    project.moved("Surface.hlsli", "Reduce.hlsl", "Tile combine(Tile left, Tile right)");
}
