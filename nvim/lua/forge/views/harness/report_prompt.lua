local M = {}

local instructions = {
  bug = [[Draft a Markdown bug report about Forge itself. Use a title describing the observable failure, then Context, Reproduction, Observed behavior, and Expected behavior sections. Include relevant versions and settings when known. Label unverified observations and reproduction steps, and distinguish suspected causes from established facts.

For a Forge session failure, inspect relevant exchange diagnostics through the session history tools if available. Include only the smallest useful excerpt, with event names, order and error codes preserved. Replace private paths, names, hosts, timestamps and identifiers with consistent placeholders or relative timing. Remove credentials, prompt text, transcripts and private payloads. Omit any excerpt that cannot be safely redacted. Do not invent evidence.]],
  feat = [[Draft a Markdown feature request for Forge itself. Use a title naming the requested capability, then Use case, Requested interface, and Expected behavior sections. Lead with the user workflow and the gap in current behavior. Give one concrete example of the proposed UI, command, configuration or API and label proposed syntax. Describe observable results, scope boundaries and relevant defaults. Leave implementation decisions out.]],
}

---@param report { kind: 'bug'|'feat', description: string }
---@return string
function M.build(report)
  local prompt = instructions[report.kind] .. ([=[

Make the report self-contained. Use a generic project if an example helps. Omit private projects, source, paths and conversation contents. Use the current conversation and any description below as context. Ask for the missing details if the report cannot be grounded in that context. Keep this turn focused on the report.

Call report_create with kind %q, a descriptive snake_case .md filename as name, and the complete Markdown as content. The tool opens the report for user review and saves it only if approved. Report the returned path after a successful save. If the review is closed or rejected, wait for user feedback before proposing another draft. On a requested revision, call report_create again with the updated draft. Keep the report local.]=]):format(report.kind)
  if report.description == "" then return prompt end
  return prompt .. "\n\nUser description\n" .. report.description
end

return M
