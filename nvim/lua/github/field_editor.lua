local editable = require("forge.editable")
local gutter = require("forge.gutter")
local keymaps = require("forge.shared.keymaps")
local specs = require("forge.shared.command_specs")
local M = {}
local namespace = vim.api.nvim_create_namespace("ForgeGithubFields")
local editors = {}

---@class GithubFieldDocument
---@field replica { buffer: integer, namespace: integer, editable: table }
---@field group integer
---@field saving? boolean|table
---@field save_pending? table
---@field pending_operation? table
---@field fields? table[]
---@field number integer
---@field active boolean
---@field repository? { owner: string, name: string }
---@field confirming? boolean
---@field review_after_save? table
---@field submitted? table[]
---@field mode? string

local function current(state)
  if state.fault or not state.native then return end
  local cursor = vim.api.nvim_win_get_cursor(0)
  local position = { row = cursor[1] - 1, column = math.min(cursor[2], #vim.api.nvim_get_current_line()) }
  return editable.guard_region(state, position, position)
end

local function scalar(region)
  return region and region ~= "body" and region ~= "review_summary" and not region:match("/body$")
end

local function warn(message)
  vim.api.nvim_echo({ { message, "WarningMsg" } }, false, {})
  return ""
end

-- Stage every phase outside the undo tree. Even an empty first chunk may
-- precede a newline, and the window may disappear before the final chunk.
local pending
require("forge.shared.paste").register("github", function(buffer)
  return editors[buffer] ~= nil
end, function(lines, phase, previous)
  local buffer = vim.api.nvim_get_current_buf()
  if phase == 1 or phase == -1 then
    local state = editors[buffer].replica.editable
    local region = current(state)
    if not region then return false end
    state.policy.pasting = true
    pending = { buffer = buffer, window = vim.api.nvim_get_current_win(), tick = vim.b.changedtick,
      cursor = vim.api.nvim_win_get_cursor(0), region = region, state = state, parts = {} }
  end
  local paste = pending
  if not paste then return false end
  paste.parts[#paste.parts + 1] = table.concat(lines, "\n")
  if phase ~= -1 and phase ~= 3 then return true end
  pending = nil
  paste.state.policy.pasting = false
  if paste.buffer ~= buffer or paste.window ~= vim.api.nvim_get_current_win()
    or paste.tick ~= vim.b.changedtick or not vim.deep_equal(paste.cursor, vim.api.nvim_win_get_cursor(0))
    or not editors[buffer] or paste.state ~= editors[buffer].replica.editable
    or paste.region ~= current(paste.state) then return false end
  local text = table.concat(paste.parts)
  if scalar(paste.region) and text:find("[\r\n]") then
    warn("This field takes one line. Paste multiline text in Description.")
    return false
  end
  return previous(vim.split(text, "\n", { plain = true }), -1)
end)

local function jump(state, direction)
  if not state.native then return end
  local positions = {}
  for _, anchor in pairs(state.native.anchor) do positions[#positions + 1] = anchor.start end
  if #positions == 0 then return end
  table.sort(positions, function(a, b) return direction * a.row < direction * b.row end)
  local row = vim.api.nvim_win_get_cursor(0)[1] - 1
  local target = positions[1]
  for _, position in ipairs(positions) do
    if direction * (position.row - row) > 0 then target = position break end
  end
  vim.cmd("normal! m'")
  vim.api.nvim_win_set_cursor(0, { target.row + 1, target.column })
end

local function edges(state)
  local region = current(state)
  if not region then return end
  local anchor = state.native.anchor[region]
  local cursor = vim.api.nvim_win_get_cursor(0)
  local first = cursor[1] - 1 == anchor.start.row
  local last = cursor[1] - 1 == anchor.finish.row
  return anchor, first, last, cursor[2]
end

local function insert_keys(buffer, state, map)
  map("i", "<CR>", function()
    if vim.fn.pumvisible() == 1 and vim.fn.complete_info({ "selected" }).selected >= 0 then return "<C-y>" end
    return scalar(current(state)) and "<Esc>" or "<CR>"
  end)
  for _, key in ipairs({ "<Left>", "<Right>", "<Up>", "<Down>", "<Del>", "<C-w>", "<C-u>" }) do
    map("i", key, function()
      if vim.fn.pumvisible() == 1 then return key end
      local anchor, first, last, column = edges(state)
      if not anchor then return "" end
      if key == "<Up>" then return first and "" or key end
      if key == "<Down>" then return last and "" or key end
      if key == "<Right>" or key == "<Del>" then
        return last and column >= anchor.finish.column and "" or key
      end
      return first and column <= anchor.start.column and "" or key
    end)
  end
  require("forge.shared.accepted_completion").attach(buffer, function()
    local anchor, first, _, column = edges(state)
    return anchor and (not first or column > anchor.start.column)
  end)
  for _, key in ipairs({ "o", "O" }) do
    map("n", key, function()
      if scalar(current(state)) then return warn("This field takes one line") end
      local _, first, last = edges(state)
      if key == "o" and last then return "A<CR>" end
      if key == "O" and first then return "0i<CR><Up>" end
      return key
    end)
  end
  for _, key in ipairs({ "i", "A" }) do
    map("n", key, function()
      local anchor = state.native and state.native.anchor.body
      if not anchor or vim.api.nvim_win_get_cursor(0)[1] ~= anchor.start.row
        or vim.api.nvim_get_current_line() ~= "Description:" then return key end
      local row = key == "i" and anchor.start.row or anchor.finish.row
      return (row + 1) .. "G0" .. key
    end)
  end
end

-- Follow direct nonrecursive remaps of native editing commands. A key bound
-- to a motion, a plugin or a different operator must keep that meaning.
local function editing_keys(mode)
  local mappings, aliases = {}, {}
  for _, mapping in ipairs(vim.api.nvim_get_keymap(mode)) do
    mappings[mapping.lhs] = mapping
    if mapping.noremap == 1 and mapping.expr == 0 and #mapping.lhs == 1 and mapping.rhs then
      local keys = aliases[mapping.rhs] or {}
      keys[#keys + 1] = mapping.lhs
      aliases[mapping.rhs] = keys
    end
  end
  return function(command)
    local double = command == "dd" or command == "cc"
    local key = double and command:sub(1, 1) or command
    local keys = {}
    if not mappings[key] and (#key == 1 or not mappings[key:sub(1, 1)]) then keys[1] = command end
    for _, alias in ipairs(aliases[key] or {}) do
      if not double or not mappings[alias .. alias] then keys[#keys + 1] = double and alias .. alias or alias end
    end
    return keys
  end
end

local function normal_keys(buffer, state, map)
  vim.keymap.set("n", "<Plug>(ForgeGithubDeleteLines)", function()
    local anchor = edges(state)
    if not anchor then return end
    local first = vim.api.nvim_win_get_cursor(0)[1] - 1
    local last = anchor.finish.row
    local lines = vim.api.nvim_buf_get_lines(buffer, first, last + 1, true)
    if vim.v.register ~= "_" then vim.fn.setreg(vim.v.register, lines, "V") end
    local column = 0
    if first > anchor.start.row then
      first = first - 1
      column = #vim.api.nvim_buf_get_lines(buffer, first, first + 1, true)[1]
    end
    vim.api.nvim_buf_set_text(buffer, first, column, last, anchor.finish.column, { "" })
    vim.api.nvim_win_set_cursor(0, { first + 1, 0 })
  end, { buffer = buffer })
  vim.keymap.set("n", "<Plug>(ForgeGithubPutValue)", function()
    local anchor = edges(state)
    if not anchor then return end
    local value = vim.fn.getreg(vim.v.register, 1, true)
    if #value ~= 1 then return end
    vim.api.nvim_buf_set_text(buffer, anchor.start.row, 0, anchor.finish.row, anchor.finish.column, value)
  end, { buffer = buffer })
  for _, key in ipairs({ "dd", "cc" }) do
    map("n", key, function()
      local anchor = edges(state)
      if not anchor then return key end
      local row = vim.api.nvim_win_get_cursor(0)[1] - 1
      local last = row + vim.v.count1 - 1
      if last > anchor.finish.row then return warn("Selection crosses a field boundary") end
      if last ~= anchor.finish.row then return key end
      if key == "cc" then return key end
      return "<Plug>(ForgeGithubDeleteLines)"
    end)
  end
  for _, key in ipairs({ "p", "P", "gp", "gP" }) do
    map("n", key, function()
      local region = current(state)
      if not region then return key end
      local register = vim.v.register
      local value = vim.fn.getreg(register, 1, true)
      local linewise = vim.fn.getregtype(register) == "V"
      if scalar(region) then
        if #value > 1 then return warn("This field takes one line") end
        if linewise then
          return "<Plug>(ForgeGithubPutValue)"
        end
      end
      return key
    end)
  end
  for _, key in ipairs({ "d", "c", "x", "s", "p", "P", "I", "A", "J", ">", "<lt>" }) do
    map("x", key, function()
      local start, finish = vim.fn.getpos("v"), vim.fn.getpos(".")
      if start[2] > finish[2] then start, finish = finish, start end
      local a, b = { row = start[2] - 1, column = 0 }, { row = finish[2] - 1, column = 0 }
      if not editable.guard_region(state, a, b) then
        warn("Selection crosses a field boundary")
        return "<Esc>"
      end
      return key
    end)
  end
end

---Check a write against the current attachment, including queued paste and repair.
---@param document GithubFieldDocument
---@return boolean
function M.can_save(document)
  local state = document.replica.editable
  if state.fault or not state.native or state.native.rejecting or state.policy and state.policy.pasting then
    warn(state.fault or "Finish the current edit before saving")
    return false
  end
  for region, field in pairs(state.region) do
    if field.pending and (region == "title" or region == "status" or region == "base")
      and vim.trim(field.pending.text[1] or "") == "" then
      warn(region .. " cannot be blank")
      return false
    end
  end
  return true
end

local function members(text)
  local names = {}
  for token in text:gmatch("[^,%s]+") do
    local name = token:gsub("^@", "")
    names[name:lower()] = "@" .. name
  end
  return names
end

local function differences(lines, action, desired, previous)
  for _, key in ipairs(vim.fn.sort(vim.tbl_keys(desired))) do
    if not previous[key] then lines[#lines + 1] = action .. desired[key] end
  end
end

---Confirm membership changes once for the complete write, including retrying a rejected draft.
---@param document GithubFieldDocument
---@param proceed fun()
---@return boolean prompted
function M.confirm(document, proceed)
  local replica = document.replica
  local state = replica.editable
  if document.confirming then return true end
  local submitted = document.submitted or type(document.saving) == "table" and document.saving.capture
  for _, edit in ipairs(submitted or {}) do
    if edit.region == "assignees" or edit.region == "reviewers" then
      document.review_after_save = nil
      warn("Wait for the assignment changes to finish, then save again.")
      return true
    end
  end
  local changes, fields = {}, {}
  for _, field in ipairs(document.fields or {}) do fields[field.region] = field end
  for _, region in ipairs({ "assignees", "reviewers" }) do
    local entry, field = state.region[region], fields[region]
    local anchor = state.native.anchor[region]
    if entry and anchor and (entry.pending or field and field.dirty) then
      local baseline = field and field.baseline or entry.baseline or ""
      local before = members(baseline)
      local after = members(vim.api.nvim_buf_get_lines(replica.buffer, anchor.start.row, anchor.start.row + 1, true)[1])
      differences(changes, region == "assignees" and "Assign " or "Request review from ", after, before)
      differences(changes, region == "assignees" and "Unassign " or "Remove review request for ", before, after)
    end
  end
  if #changes == 0 then return false end
  local tick, sequence = vim.api.nvim_buf_get_changedtick(replica.buffer), state.sequence
  local repository = document.repository
  local name = repository and (repository.owner .. "/" .. repository.name) or "GitHub"
  local function valid()
    return document.active and replica == document.replica and vim.api.nvim_buf_is_valid(replica.buffer)
      and state.sequence == sequence and vim.api.nvim_buf_get_changedtick(replica.buffer) == tick
  end
  local function finish(yes)
    document.confirming = nil
    if yes and valid() then return proceed() end
    document.review_after_save = nil
    if yes then warn("Document changed. Review the fields and save again.") end
  end
  document.confirming = true
  -- BufWriteCmd restores the writing window when it returns.
  vim.schedule(function()
    if not valid() or vim.api.nvim_get_current_buf() ~= replica.buffer then return finish(false) end
    require("forge.infra.choice_popup").open({
      relative = "editor",
      title = ("Save %s #%d?"):format(name, document.number),
      details = changes,
      options = { { key = "y", label = "Save all changes", value = true } },
      cancel_keys = { "q", "n", "<Esc>" },
      cancel_label = "Keep editing",
      on_choice = finish,
    })
  end)
  return true
end

---Restore only unsubmitted header values. A submitted draft must settle first.
---@param document GithubFieldDocument
---@return boolean
function M.discard(document)
  local replica = document.replica
  local state = replica.editable
  local restore, known = {}, {}
  for _, field in ipairs(document.fields or {}) do
    if field.dirty or field.uncertain then
      warn("Resolve the previous GitHub write before discarding local edits")
      return false
    end
    known[field.region] = true
  end
  if not state.native or state.native.rejecting or state.fault then return false end
  for region, entry in pairs(state.region) do
    if entry.pending then
      local anchor = state.native.anchor[region]
      if not anchor or not entry.baseline or not known[region] then
        warn("Finish the active comment before switching views")
        return false
      end
      restore[#restore + 1] = { start = anchor.start, finish = anchor.finish, text = entry.baseline }
    end
  end
  table.sort(restore, function(a, b) return a.start.row > b.start.row end)
  local previous = vim.bo[replica.buffer].modifiable
  vim.bo[replica.buffer].modifiable = true
  for _, field in ipairs(restore) do
    vim.api.nvim_buf_set_text(replica.buffer, field.start.row, field.start.column,
      field.finish.row, field.finish.column, vim.split(field.text, "\n", { plain = true }))
  end
  vim.bo[replica.buffer].modifiable = previous
  return not editable.suspend_generated_text(state)
end

---Install cursor ownership and native text editing for a document lifetime.
---@param document GithubFieldDocument
function M.attach(document)
  local replica = document.replica
  local buffer, state = replica.buffer, replica.editable
  local policy = { namespace = replica.namespace, single_line = scalar,
    saving = function() return document.saving or document.save_pending or document.pending_operation end }
  state.policy = policy
  editors[buffer] = document
  local group = vim.api.nvim_create_augroup("ForgeGithubFields" .. buffer, { clear = true })
  local function listen(events, callback)
    vim.api.nvim_create_autocmd(events, { group = group, buffer = buffer, callback = callback })
  end
  listen("BufWipeout", function()
    editors[buffer] = nil
    if pending and pending.buffer == buffer then pending = nil end
  end)
  listen({ "CursorMoved", "BufWinEnter", "WinEnter", "ModeChanged", "TextChanged" }, function()
    gutter.focus_empty_value(replica)
  end)
  listen({ "WinLeave", "BufLeave" }, function() gutter.release_blank(replica) end)
  listen("InsertEnter", function()
    local region = current(state)
    if region then policy.lock = { region = region, window = vim.api.nvim_get_current_win() } end
  end)
  listen({ "InsertLeave", "WinLeave", "BufLeave" }, function() policy.lock = nil end)
  listen("ModeChanged", function()
    if not vim.api.nvim_get_mode().mode:match("^[iR]") then policy.lock = nil end
  end)
  listen("CursorMovedI", function()
    local lock = policy.lock
    if lock and (lock.window ~= vim.api.nvim_get_current_win() or lock.region ~= current(state)) then
      policy.lock = nil
      vim.cmd.stopinsert()
    end
  end)
  local keys = { n = editing_keys("n"), x = editing_keys("x") }
  local function map(mode, key, action)
    local bindings = keys[mode] and keys[mode](key) or { key }
    for _, binding in ipairs(bindings) do
      vim.keymap.set(mode, binding, action, { buffer = buffer, expr = true, silent = true })
    end
  end
  insert_keys(buffer, state, map)
  normal_keys(buffer, state, map)
end

---Get the current editor and its writable field for repository completions.
---@return GithubFieldDocument?, string?
function M.focus()
  local document = editors[vim.api.nvim_get_current_buf()]
  if document then return document, current(document.replica.editable) end
end

---Bind document commands using the common command spec and configured keys.
---@param document GithubFieldDocument
---@param actions table<string, function>
---@return ForgeCommandBindings
function M.bind(document, actions)
  local function move(direction)
    jump(document.replica.editable, direction)
    gutter.focus_empty_value(document.replica)
  end
  actions.next_field = function() move(1) end
  actions.previous_field = function() move(-1) end
  local bindings
  actions.help = function()
    local rows = vim.list_extend({}, bindings.binding)
    if document.commands then vim.list_extend(rows, document.commands.binding) end
    keymaps.show_bindings_help(rows, "GitHub document")
  end
  bindings = keymaps.bind_commands(document.replica.buffer, "github", specs.view_specs.github, actions)
  return bindings
end

---Style only the changed field. Labels are outside the buffer text.
---@param document GithubFieldDocument
---@return boolean
function M.dirty(document)
  local replica = document.replica
  local state = replica.editable
  if not state.native or state.native.rejecting then return vim.bo[replica.buffer].modified end
  local modified = false
  vim.api.nvim_buf_clear_namespace(replica.buffer, namespace, 0, -1)
  local dirty = {}
  for _, field in ipairs(document.fields or {}) do
    dirty[field.region] = field.dirty or field.uncertain
  end
  for region, entry in pairs(state.region) do
    local anchor = state.native.anchor[region]
    if entry.pending or dirty[region] then
      modified = true
      if anchor then
        local row = region == "body" and math.max(0, anchor.start.row - 1) or anchor.start.row
        vim.api.nvim_buf_set_extmark(replica.buffer, namespace, row, 0, { number_hl_group = "DiagnosticWarn" })
      end
    end
  end
  return modified or state.fault ~= nil or document.saving ~= nil and document.saving ~= false
end

return M
