pub(super) fn check(project: &crate::Project) {
    // The sort follows the method rename. Consumers still read the MeasuredPercent key.
    project.replace("Quality.psm1", "[double] MeasuredPercent()", "[double] CoveragePercent()");
    project.replace("Handover.ps1", "$_.MeasuredPercent()", "$_.CoveragePercent()");
    project.replace("Quality.psm1", "MeasuredPercent = $Audit.MeasuredPercent()", "MeasuredPercent = $Audit.CoveragePercent()");
    project.replace("Network.psm1", "Station.Classify($this.Height)", "Station.BandForHeight($this.Height)");
    project.keep("Network.psm1", "[Band] Classify()");
}
