local M = {}
local duration = require("forge.render.harness.duration")

--- Keeps a heading within its display width without adding continuation rows.
---@param text string
---@param width? integer
---@return string
local function truncate_heading(text, width)
  if not width or vim.fn.strdisplaywidth(text) <= width then return text end
  local fragment = ""
  for char_index = 0, vim.fn.strchars(text) - 1 do
    local character = vim.fn.strcharpart(text, char_index, 1)
    if vim.fn.strdisplaywidth(fragment .. character .. "…") > width then break end
    fragment = fragment .. character
  end
  return fragment .. "…"
end

--- Tokenizes a command string into commands, options, and arguments with highlight categories.
---@param command string Shell command string.
---@param expects_command? boolean True if first token is expected to be a command name.
---@return table[] tokens Array of `{ first: integer, last: integer, text: string, group: string }` token tables.
local function command_token_list(command, expects_command)
  local token_list = {}
  local next_is_command = expects_command ~= false
  local search_start = 1
  while true do
    local token_start, token_end, token = command:find("(%S+)", search_start)
    if not token_start then break end
    local group = "ForgeHarnessArgument"
    if next_is_command then
      group = "ForgeHarnessCommand"
      next_is_command = false
    elseif token:match("^%-%-?") then
      group = "ForgeHarnessOption"
    end
    token_list[#token_list + 1] = {
      first = token_start,
      last = token_end,
      text = token,
      group = group,
    }
    if token == "|" or token == ";" or token == "&&" then next_is_command = true end
    search_start = token_end + 1
  end
  return token_list
end

--- Get observed elapsed time, retaining the terminal timestamp when available.
---@param tool table Tool descriptor table.
---@param now_ms? number Current render timestamp in milliseconds.
---@return string duration Observed duration with units or an unavailable marker.
local function tool_duration(tool, now_ms)
  if type(tool.started_at_ms) ~= "number" then return duration.tool(nil) end
  local finish = tool.completed_at_ms
  local status = tostring(tool.status or ""):lower()
  if type(finish) ~= "number" then
    local terminal = { completed = true, complete = true, success = true, succeeded = true,
      failed = true, error = true, denied = true, declined = true, rejected = true,
      cancelled = true, canceled = true, interrupted = true, unknown = true }
    if terminal[status] then return duration.tool(nil) end
    finish = now_ms or os.time() * 1000
  end
  return duration.tool(math.max(0, finish - tool.started_at_ms))
end

--- Extracts tool name and argument substrings from an MCP call signature.
---@param title string Full MCP invocation string.
---@return string name Tool function name.
---@return string? arguments Argument payload string, or nil.
local function mcp_title_parts(title)
  local name, arguments = title:match("^(.-)%((.*)%)$")
  return name or title, arguments
end

--- Renders one width-bounded invocation heading.
---@param tool table
---@param width? integer
---@param indent? string
---@param now_ms? number
---@return table[]
function M.heading_lines(tool, width, indent, now_ms)
  local title = tool.kind == "command" and require("forge.render.harness.command").display(tool.title or "command", tool.shell) or (tool.title or "tool")
  title = title:gsub("%s+", " ")
  local prefix = (indent or "") .. "• " .. tool_duration(tool, now_ms) .. " "
  local text = truncate_heading(prefix .. title, width)
  local fragment = text:sub(#prefix + 1)
  return { {
    text = text,
    command = tool.kind == "command" and fragment or nil,
    command_offset = tool.kind == "command" and math.min(#prefix, #text) or nil,
    title_fragment = tool.kind == "tool_call" and fragment or nil,
  } }
end

--- Checks if a tool descriptor represents a failed or denied execution state.
---@param tool table Tool descriptor table.
---@return boolean failed True if tool execution failed or was denied.
function M.failed(tool)
  if tool.failed == true then return true end
  local status = tostring(tool.status or ""):lower()
  return status == "failed" or status == "error" or status == "denied" or status == "rejected"
end

--- Formats a single-line summary heading string for a tool call.
---@param tool table Tool descriptor table.
---@param now_ms? number Current render timestamp in milliseconds.
---@return string heading Formatted heading string.
function M.heading(tool, now_ms)
  local kind = tool.kind or "tool_call"
  local duration = tool_duration(tool, now_ms)
  local title = kind == "command" and require("forge.render.harness.command").display(tool.title or "command", tool.shell) or (tool.title or "tool")
  return ("• %s %s"):format(duration, title)
end

--- Applies command token highlight records for a single command line.
---@param result table Target render collection table.
---@param line integer One-based buffer line index.
---@param command string Command line string.
---@param offset integer Column offset of command text on the line.
function M.highlight_command(result, line, command, offset)
  for _, token in ipairs(command_token_list(command)) do
    result.highlights[#result.highlights + 1] = {
      line = line,
      first = offset + token.first - 1,
      last = offset + token.last,
      group = token.group,
    }
  end
end

--- Highlights multiple wrapped lines of a shell command invocation.
---@param result table Target render collection table.
---@param heading_line_list table[] Array of heading line records.
function M.highlight_command_lines(result, heading_line_list)
  local expects_command = true
  for _, heading_line in ipairs(heading_line_list) do
    local token_list = command_token_list(heading_line.command or "", expects_command)
    for _, token in ipairs(token_list) do
      result.highlights[#result.highlights + 1] = {
        line = heading_line.line,
        first = heading_line.command_offset + token.first - 1,
        last = heading_line.command_offset + token.last,
        group = token.group,
      }
    end
    if #token_list > 0 then
      local final = token_list[#token_list].text
      expects_command = final == "|" or final == ";" or final == "&&"
    end
  end
end

--- Highlights MCP tool name and arguments across wrapped tool call heading lines.
---@param result table Target render collection table.
---@param tool table Tool descriptor table.
---@param heading_line_list table[] Array of heading line records.
function M.highlight_tool_call_lines(result, tool, heading_line_list)
  local name, arguments = mcp_title_parts(tool.title or "tool")
  local title_offset = 0
  for _, heading_line in ipairs(heading_line_list) do
    local text = heading_line.text or ""
    local fragment = heading_line.title_fragment or ""
    local fragment_length = #fragment
    if fragment_length > 0 then
      local fragment_start = #text - fragment_length + 1
      local fragment_end = title_offset + fragment_length
      local name_end = #name
      if title_offset < name_end then
        local highlighted_end = math.min(fragment_end, name_end)
        result.highlights[#result.highlights + 1] = {
          line = heading_line.line,
          first = fragment_start - 1,
          last = fragment_start + highlighted_end - title_offset - 1,
          group = "ForgeHarnessMcpName",
        }
      end
      local argument_end = name_end + #(arguments or "") + 1
      if arguments and fragment_end > name_end + 1 and title_offset < argument_end then
        local argument_start = math.max(title_offset + 1, name_end + 2)
        local highlighted_end = math.min(fragment_end, argument_end)
        result.highlights[#result.highlights + 1] = {
          line = heading_line.line,
          first = fragment_start + argument_start - title_offset - 2,
          last = fragment_start + highlighted_end - title_offset - 1,
          group = "ForgeHarnessMcpArguments",
        }
      end
      title_offset = fragment_end
    end
  end
end

--- Builds syntax-highlighted chunk tuples for collapsed tool calls.
---@param tool table Tool descriptor table.
---@param indent? string Indentation prefix string.
---@param visible_text? string Visible fold text string.
---@param now_ms? number Current render timestamp in milliseconds.
---@return table[] chunks Array of `[text, hl_group]` chunk tuples.
function M.foldtext_chunks(tool, indent, visible_text, now_ms)
  local prefix = (indent or "") .. "• "
  local bullet_group = M.failed(tool) and "ForgeHarnessToolFailure" or "ForgeHarnessToolSuccess"
  local status = tostring(tool.status or ""):lower()
  local status_label = ""
  if status == "denied" or status == "rejected" then
    bullet_group = "ForgeHarnessToolDenied"
  elseif status == "cancelled" or status == "canceled" then
    bullet_group = "ForgeHarnessToolCancelled"
  elseif status == "interrupted" or status == "unknown" then
    bullet_group = "ForgeHarnessToolInterrupted"
    status_label = status == "unknown" and " · Unknown" or " · Interrupted"
  end
  local kind = tool.kind or "tool_call"
  local duration = tool_duration(tool, now_ms)
  if kind ~= "command" then
    if kind ~= "tool_call" then
      return {
        { (indent or "") .. "•", bullet_group },
        { (" %s %s%s"):format(duration, tool.title or "tool", status_label), "Normal" },
      }
    end
    local name, arguments = mcp_title_parts(tool.title or "tool")
    local chunk_list = {
      { (indent or "") .. "•", bullet_group },
      { " " .. duration .. " ", "Normal" },
      { name, "ForgeHarnessMcpName" },
    }
    if arguments ~= nil then
      chunk_list[#chunk_list + 1] = { "(", "Normal" }
      chunk_list[#chunk_list + 1] = { arguments, "ForgeHarnessMcpArguments" }
      chunk_list[#chunk_list + 1] = { ")", "Normal" }
    end
    if status_label ~= "" then chunk_list[#chunk_list + 1] = { status_label, "Normal" } end
    return chunk_list
  end

  if visible_text and not visible_text:find("• ", 1, true) then
    local command = visible_text:match("^%s*(.*)$") or visible_text
    local leading = visible_text:sub(1, #visible_text - #command)
    local chunk_list = leading ~= "" and { { leading, "Normal" } } or {}
    local previous_end = 0
    for _, token in ipairs(command_token_list(command, false)) do
      if token.first > previous_end + 1 then
        chunk_list[#chunk_list + 1] = { command:sub(previous_end + 1, token.first - 1), "Normal" }
      end
      chunk_list[#chunk_list + 1] = { token.text, token.group }
      previous_end = token.last
    end
    return chunk_list
  end

  local command = require("forge.render.harness.command").display(tool.title or "command", tool.shell)
  local chunk_list = {
    { prefix:sub(1, -2), bullet_group },
    { " " .. duration .. " ", "Normal" },
  }
  local previous_end = 0
  for _, token in ipairs(command_token_list(command)) do
    if token.first > previous_end + 1 then
      chunk_list[#chunk_list + 1] = { command:sub(previous_end + 1, token.first - 1), "Normal" }
    end
    chunk_list[#chunk_list + 1] = { token.text, token.group }
    previous_end = token.last
  end
  if previous_end < #command then chunk_list[#chunk_list + 1] = { command:sub(previous_end + 1), "Normal" } end
  if status_label ~= "" then chunk_list[#chunk_list + 1] = { status_label, "Normal" } end
  return chunk_list
end

--- Strips ANSI escape sequences and splits tool output text into clean lines.
---@param output string? Raw output text string.
---@return string[] lines Array of sanitized output line strings.
function M.output_lines(output)
  local normalized = tostring(output or ""):gsub("\r\n", "\n"):gsub("\r", "")
  normalized = vim.fn.substitute(normalized, "\\%x1b\\[[0-?]*[ -/]*[@-~]", "", "g")
  local lines = vim.split(normalized, "\n", { plain = true })
  while #lines > 0 and lines[#lines] == "" do table.remove(lines) end
  return lines
end

return M
