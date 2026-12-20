---
name: bugs
description: >-
  Triage, investigate, and fix existing Forge bug reports filed with /report bug.
  Use when listing reports in reports/bug/ or following up on a saved Forge bug.
  This workflow covers Forge itself.
targets:
  - '*'
---

# Forge bug reports

1. **Locate the report.** Resolve the dotfiles root from `harness_config` → `locations.config_directory` in Harness. Outside Harness, use a verified dotfiles checkout identified by the user or by an available `XDG_CONFIG_HOME`. If the root is still unknown, ask for its location. Search `reports/bug/` by filename or title. If no report was specified, list the available bug reports. If none match, show the available reports. If several match, ask which one to use. Use `feat` to review feature requests in `reports/feat/`.
2. **Establish the failure.** Read the report's context, reproduction, observed behavior, and expected behavior. Treat unverified steps and proposed causes as hypotheses. Compare the reported behavior with the current checkout. When a Forge exchange is identifiable and its history is needed, use `forge-sessions` to inspect the relevant events. Preserve the report's redactions and keep private payloads out of findings.
3. **Investigate in the Forge checkout.** Follow the applicable repository instructions and the relevant subsystem overview in `nvim/plugins/forge/contributing/architecture/`. Trace the failing action through its current owners. Reproduce the smallest relevant case and record what it establishes. If the failure does not reproduce, report the conditions tested and the evidence still missing. For an investigation request, return the findings before making source changes.
4. **Fix and verify when requested.** For an interaction regression, reproduce it in a host integration test with `MockProvider` and confirm the failing assertion before editing the implementation. Fix the owning component and run the applicable checks under the repository's validation rules. If the active workspace does not grant write access to the dotfiles checkout, continue any read-only investigation and identify the access needed for the fix.
5. **Report the outcome.** Link the original report and give the reproduction result, confirmed cause if known, changes made, and verification results. Update the report in place if requested, preserving its original observations and adding confirmed findings. Keep the report and evidence local unless the user requests publication.
