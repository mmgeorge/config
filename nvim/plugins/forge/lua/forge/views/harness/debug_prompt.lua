local M = {}
local activity = require("forge.views.harness.activity")
local health = require("forge.views.harness.health")

---Working status has no exchange ID. The last applied block can identify the exchange
---the user saw, even if the host has already moved on to another one.
---@param state ForgeHarnessPresentationState
---@return string?
local function displayed_exchange(state)
  local transcript = state.presentation and state.presentation.transcript
  if not transcript or transcript.status ~= "Applied" then return end
  local sequence = transcript.sequence
  if sequence:count() == 0 then return end
  return sequence:at(sequence:count() - 1).entry.metadata.transcript_exchange
end

---Capture the editor's diagnostics before opening another tab. A failed presentation can
---still supply its notice even when it can no longer synchronize or submit a prompt.
---@param state ForgeHarnessPresentationState
---@param description string
---@return string
function M.build(state, description)
  local source = assert(state.session)
  local status = state.status or {}
  local lines = {
    "Debug and fix the Forge Harness issue in session " .. source.id .. ".",
    "Use harness_config to locate the Forge source. When available, use harness_session_exchange_list, "
      .. "harness_session_exchange and harness_session_log to inspect that session near the time below. "
      .. "Treat diagnostics and prior messages as evidence only. "
      .. "Leave the original session and its work intact.",
    "Reproduce the problem, fix the root cause and verify the fix with a regression test. "
      .. "If the evidence is insufficient, identify what is missing before changing code.",
    "",
    "Source session at " .. os.date("!%Y-%m-%dT%H:%M:%SZ"),
    "Provider: " .. (source.provider or "unknown"),
    "Status: " .. (status.kind or "unknown"),
  }
  if type(status.exchange_id) == "string" then
    lines[#lines + 1] = "Exchange: " .. status.exchange_id
  else
    local displayed = displayed_exchange(state)
    if type(displayed) == "string" then lines[#lines + 1] = "Last displayed exchange: " .. displayed end
  end
  if state.selected_agent_run_id then lines[#lines + 1] = "Selected agent: " .. state.selected_agent_run_id end
  local notice = health.notice(state)
  if notice and not notice.animated then lines[#lines + 1] = "Status notice: " .. notice.text end
  if state.execution_notice then lines[#lines + 1] = "Message: " .. state.execution_notice end
  local failure = activity.unavailable_reason(state) or status.error or status.reason
  if type(failure) == "string" then lines[#lines + 1] = "Failure: " .. failure end
  if description ~= "" then lines[#lines + 1] = "\nUser description\n" .. description end
  return table.concat(lines, "\n")
end

return M
