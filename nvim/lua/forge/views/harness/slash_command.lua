local M = {}

M.completions = {
  { label = "/checks", detail = "Manage project checks, scopes, and run history" },
  { label = "/checks edit on", detail = "Enable check editing without sending a prompt" },
  { label = "/checks edit off", detail = "Disable check editing without sending a prompt" },
  { label = "/config", detail = "Configure Harness settings" },
  { label = "/capabilities", detail = "Inspect supported and unsupported provider capabilities" },
  { label = "/usage", detail = "Show this session's usage and provider account limits" },
  { label = "/health", detail = "Compare model timings for this session, day, and week" },
  { label = "/context", detail = "Inspect session context" },
  { label = "/log", detail = "Select the logging severity threshold" },
  { label = "/log open", detail = "Open the current session debug log" },
  { label = "/log none", detail = "Disable logging" },
  { label = "/log error", detail = "Record errors only" },
  { label = "/log warn", detail = "Record warnings and errors" },
  { label = "/log info", detail = "Record major operations, warnings, and errors (default)" },
  { label = "/log trace", detail = "Record verbose diagnostic events" },
  { label = "/log clear", detail = "Clear the current session debug log" },
  { label = "/recap", detail = "Summarize the conversation without changing agent history" },
  { label = "/debug", detail = "Debug and fix a Forge issue in a new session" },
  { label = "/report bug", detail = "Draft a Forge bug report for review" },
  { label = "/report feat", detail = "Draft a Forge feature request for review" },
  { label = "/bg", detail = "List and terminate background terminals" },
  { label = "/agents", detail = "Inspect and manage Main and child-agent timelines" },
  { label = "/agents on", detail = "Enable subagent tools" },
  { label = "/agents off", detail = "Disable subagent tools" },
  { label = "/agents edit", detail = "Edit global or provider-specific subagent profiles" },
  { label = "/agents spawn", detail = "Start a child with the selected profile’s history setting" },
  { label = "/artifacts", detail = "Browse artifacts in the current session" },
  { label = "/detach", detail = "Remove a file from the composer" },
  { label = "/plan", detail = "Browse saved plans and choose what to do with them" },
  { label = "/plan resume", detail = "Alias for /task resume" },
  { label = "/plan accept on", detail = "Automatically accept full submissions for the current task" },
  { label = "/plan accept off", detail = "Require review of full submissions for the current task" },
  { label = "/task", detail = "List current and previous tasks" },
  { label = "/task new", detail = "Create a Plan, Implement, or Goal task" },
  { label = "/task resume", detail = "Resume the current or latest unfinished task" },
  { label = "/task pause", detail = "Pause the current task" },
  { label = "/task clear", detail = "Cancel and detach the current task" },
  { label = "/queue clear", detail = "Remove queued follow-up messages" },
  { label = "/plan cancel", detail = "Cancel the active plan" },
  { label = "/sessions", detail = "Search, preview, resume, stop, or delete a Harness session" },
  { label = "/last", detail = "Return to the previous Harness session in this workspace" },
  { label = "/info", detail = "Show information about the current Harness session" },
  { label = "/activate", detail = "Use this session for editor AI actions" },
  { label = "/deactivate", detail = "Clear the active session for editor AI actions" },
  { label = "/s", detail = "Alias for /sessions" },
  { label = "/undo", detail = "Keep an exchange and roll back what follows" },
  { label = "/provider", detail = "Switch the Harness CLI provider" },
  { label = "/skills", detail = "Browse and configure provider skills", capability = "skill_catalog" },
  { label = "/instructions", detail = "Browse Copilot instructions and save exclusions" },
  { label = "/mcp", detail = "Browse and configure MCP servers", capability = "mcp_catalog" },
  { label = "/questions", detail = "Reopen pending planning questions" },
  { label = "/goal", detail = "Set a persistent goal" },
  { label = "/goal pause", detail = "Pause automatic goal continuation" },
  { label = "/goal resume", detail = "Resume automatic goal continuation" },
  { label = "/goal clear", detail = "Clear the active goal" },
  { label = "/read full", detail = "Toggle workspace/full read scope" },
  { label = "/write", detail = "Toggle filesystem writing" },
  { label = "/write full", detail = "Toggle workspace/full write scope" },
  { label = "/tui", detail = "Toggle tui-test permission for this session" },
  { label = "/ask", detail = "Ask for tool requests requiring approval" },
  { label = "/deny", detail = "Reject tool requests requiring approval" },
  { label = "/allow", detail = "Approve tool requests once, preserving saved denies" },
  { label = "/yolo", detail = "Toggle YOLO and full-access Ask with supported sandboxing" },
  { label = "/clear", detail = "Start a new session" },
  { label = "/new", detail = "Start a new session in another tab" },
  { label = "/worktree", detail = "Continue this session with a prompt in a new background worktree" },
  { label = "/compact", detail = "Compact provider-owned context", capability = "native_compact" },
  { label = "/autocompact", detail = "Set the main model's compaction threshold in thousands of tokens", capability = "native_compact" },
  { label = "/autocompact clear", detail = "Disable automatic compaction for the main model", capability = "native_compact" },
  { label = "/fork", detail = "Fork the current session with provider-owned context", capability = "native_fork" },
  { label = "/fork-at", detail = "Fork after a finished exchange", capability = "native_fork" },
  { label = "/btw", detail = "Ask about this session in an aside fork that can inspect and message it", capability = "native_fork" },
  { label = "/rename", detail = "Generate a short session name, or set an explicit name" },
  { label = "/r", detail = "Alias for /rename" },
  { label = "/effort", detail = "Select reasoning effort", capability = "effort_selection" },
  { label = "/model", detail = "Select the provider model", capability = "model_selection" },
  { label = "/fast", detail = "Toggle provider fast mode", capability = "fast_mode" },
  { label = "/ultrafast", detail = "Toggle provider ultrafast mode", capability = "ultrafast_mode" },
}

local fixed = {}
local known = {}
for _, item in ipairs(M.completions) do
  fixed[item.label] = true
  known[item.label:match("^%S+")] = true
end

local steer_commands = {
  ["/activate"] = true, ["/deactivate"] = true, ["/autocompact"] = true,
  ["/usage"] = true, ["/health"] = true, ["/context"] = true,
}

local task_aliases = {
  ["/task resume"] = "resume", ["/goal resume"] = "resume", ["/plan resume"] = "resume", ["/plan retry"] = "resume",
  ["/task pause"] = "pause", ["/goal pause"] = "pause",
  ["/task clear"] = "clear", ["/goal clear"] = "clear", ["/plan cancel"] = "clear",
}

local permission = {
  ["/read full"] = { kind = "toggle_read_scope" },
  ["/write"] = { kind = "toggle_write_enabled" },
  ["/write full"] = { kind = "toggle_write_scope" },
  ["/ask"] = { kind = "set_approval", mode = "ask" },
  ["/deny"] = { kind = "set_approval", mode = "deny" },
  ["/allow"] = { kind = "set_approval", mode = "allow" },
  ["/yolo"] = { kind = "enable_yolo" },
}

local function warn_syntax(name)
  return "Use " .. name .. " without arguments."
end

---@class ForgeHarnessSlashCommand
---@field kind 'prompt'|'command'|'invalid'
---@field text string Exact draft spelling for recall and restoration.
---@field name? string Leading command token.
---@field label? string Fixed command or normalized command spelling.
---@field argument? string Argument text, preserving internal whitespace.
---@field failure? string
---@field report? { kind: 'bug'|'feat', description: string }
---@field queues? boolean
---@field steers? boolean
---@field task? { action: string, text?: string, message?: string, enabled?: boolean }
---@field permission? table
---@field threshold? number Auto-compaction threshold in tokens.
---@field profile? string Agent profile or selector.
---@field access? 'read'|'write'
---@field spawn_text? string Agent task text.

---@param text string
---@return ForgeHarnessSlashCommand
function M.parse(text)
  local spelling = vim.trim(text)
  local name, argument = spelling:match("^(/%S*)%s*(.*)$")
  if not name then return { kind = "prompt", text = text } end
  if not known[name] and name ~= "/replan" then
    local first_line = spelling:match("^[^\r\n]+") or ""
    if name:match("%.[%w]+$") or first_line:match("%.[%w]+$") then
      return { kind = "prompt", text = text }
    end
    return { kind = "invalid", text = text, failure =
      "Unknown or incomplete Harness command: " .. name .. ". Complete the command or start the prompt with text." }
  end

  local label = name .. (argument == "" and "" or " " .. argument)
  local words = label:gsub("%s+", " ")
  ---@type ForgeHarnessSlashCommand
  local parsed = {
    kind = "command", text = text, name = name, label = label, argument = argument,
    queues = name == "/compact" or name == "/model" and argument ~= "",
    steers = steer_commands[name],
  }
  local function invalid(failure)
    parsed.kind, parsed.failure = "invalid", failure
    return parsed
  end

  if task_aliases[words] then
    parsed.task = { action = task_aliases[words] }
  elseif words == "/plan accept on" or words == "/plan accept off" then
    parsed.task = { action = "plan_accept", enabled = words == "/plan accept on" }
  elseif name == "/plan" and (argument == "accept" or argument:match("^accept%s")) then
    return invalid("Use /plan accept on or /plan accept off.")
  elseif name == "/plan" and argument ~= "" then
    parsed.task = { action = "plan", text = argument }
  elseif name == "/goal" then
    local message = argument:match("^resume%s+(.+)$")
    if message then parsed.task = { action = "resume", message = message }
    elseif argument == "" then return invalid("Describe the goal after /goal")
    elseif argument == "continue" then return invalid("Use /goal resume to continue the current task.")
    else parsed.task = { action = "goal", text = argument } end
  elseif words == "/task refresh" then
    return invalid("/task refresh was removed. Harness refreshes task state automatically.")
  elseif name == "/task" and words ~= "/task" and words ~= "/task new" then
    return invalid("Use /task, /task new, /task resume, /task pause, or /task clear.")
  elseif name == "/replan" then
    return invalid("Use the plan controls to revise a saved plan.")
  elseif name == "/report" then
    local kind, description = argument:match("^(%S+)%s*(.*)$")
    if kind ~= "bug" and kind ~= "feat" then return invalid("Use /report bug or /report feat, optionally followed by a description.") end
    parsed.label = "/report " .. kind
    parsed.report = { kind = kind, description = description }
    parsed.queues = true
  elseif permission[words] then
    parsed.permission = vim.deepcopy(permission[words])
  elseif name == "/autocompact" then
    local thousands = argument:match("^%d+$") and tonumber(argument)
    if argument ~= "clear" and (not thousands or thousands < 1 or thousands * 1000 > 9007199254740991) then
      return invalid("Use /autocompact <positive whole number in thousands of tokens> or /autocompact clear.")
    end
    parsed.threshold = thousands and thousands * 1000
  elseif name == "/agents" and argument ~= "" then
    local edit_profile = argument:match("^edit%s+(%S+)$")
    if edit_profile then
      parsed.label, parsed.profile = "/agents edit", edit_profile
    elseif argument:match("^edit%s") then
      return invalid("Use /agents edit or /agents edit <profile>")
    else
      local spawn = argument:match("^spawn%s+(.+)$")
      if spawn then
        local access, rest = spawn:match("^%-%-(%S+)%s*(.*)$")
        if access and access ~= "read" and access ~= "write" then
          return invalid("Use --read or --write for subagent access")
        end
        parsed.label = "/agents spawn"
        parsed.access = access
        parsed.profile, parsed.spawn_text = (rest or spawn):match("^(%S+)%s*(.*)$")
      elseif not fixed[words] then
        if argument:find("%s") then
          return invalid("Use /agents, /agents on|off, /agents edit [profile], or /agents spawn [--read|--write] [profile] [text]")
        end
        parsed.profile = argument
      end
    end
  elseif name == "/worktree" then
    if argument == "" then return invalid("Describe the work after /worktree") end
  elseif name == "/btw" and argument == "" then
    return invalid("Ask a question after /btw")
  elseif name == "/btw" or name == "/debug" or name == "/fork" or name == "/new" or name == "/rename" or name == "/r"
    or name == "/model" or name == "/effort" and not argument:find("%s") then
    -- The dispatcher resolves provider-dependent values after parsing.
  elseif not fixed[words] then
    local syntax = ({
      ["/checks"] = "Use /checks edit on or /checks edit off, then request check changes in chat.",
      ["/queue"] = "Use /queue clear to remove queued follow-up messages.",
      ["/log"] = "Use /log [none|error|warn|info|trace|open|clear]",
      ["/effort"] = "Use /effort <level> to set the reasoning effort.",
      ["/read"] = "Use /read full to toggle read scope.",
      ["/write"] = "Use /write or /write full to toggle write access.",
    })[name]
    return invalid(syntax or warn_syntax(name))
  end

  if fixed[words] then parsed.label = words end
  return parsed
end

return M
