pub(super) fn check(project: &crate::Project) {
    // The reduction helper relocates with its signature intact. Its caller stays in the reduction loop.
    project.delete("Surface.hlsli", "Tile combine(Tile left, Tile right)");
    project.insert("Reduce.hlsl", "Tile combine(Tile left, Tile right)");
    project.replace(
        "Surface.hlsli",
        "float normalizeDepth(SamplePoint point)",
        "float weightedDepth(SamplePoint point)",
    );
    project.insert("Reduce.hlsl", "if (lane == 0) writeSummary(tile.xy, scratch[0]);");
    project.keep("Reduce.hlsl", "scratch[lane] = combine(scratch[lane], scratch[lane + stride]);");
}
