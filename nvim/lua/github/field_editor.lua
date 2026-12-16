local editable = require("forge.editable")
local picker = require("github.field_picker")
local projects = require("github.projects")
local sidebar = require("github.sidebar")
local keymaps = require("forge.shared.keymaps")
local specs = require("forge.shared.command_specs")
local M = {}
local namespace = vim.api.nvim_create_namespace("ForgeGithubFields")
---@type table<integer, GithubFieldDocument>
local editors = {}

---@class GithubFieldDocument
---@field replica table
---@field notice fun(message: string)
---@field actor? string
---@field group integer
---@field saving? boolean|table
---@field save_field fun(region: string, done?: fun(failure?: string)) Save one field after confirmation.
---@field save_pending? table
---@field pending_operation? table
---@field comment_running? boolean
---@field lifecycle_running? boolean
---@field submission_running? boolean
---@field save_recovering? boolean
---@field rebinding? boolean
---@field host_lost? boolean
---@field refreshing? boolean
---@field resolving? boolean
---@field fields? table[]
---@field number integer
---@field active boolean
---@field repository? { owner: string, name: string }
---@field confirming? boolean
---@field review_after_save? table
---@field submitted? table[]
---@field mode? string
---@field replies? table[]
---@field show_help? fun()
---@field project_rows? table<integer, table>
---@field project_saving? boolean
---@field sidebar? table
---@field header? table[]
---@field field_actions? table
---@field preview? table

---Keep project inputs in the same physical source as the conversation.
---They have local identities and never become native editable regions.
function M.project_rows(document, rows, parent)
  document.project_rows = {}
  local header = {}
  for index, row in ipairs(rows) do
    local id = row.block or document.replica.sequence:at(index - 1).id
    header[index] = sidebar.field(id)
    local region = header[index].region
    if region and not document.replica.editable.native then
      local anchor = require("forge.buffer").region_anchor(document.replica, region)
      header[index].column = anchor and anchor.start.column
    end
  end
  local project_fields = document.mode == "batched" and {} or projects.rows(document)
  for _, field in ipairs(project_fields) do
    local row = #rows
    if field.column then document.project_rows[row] = field end
    local column = field.column or #field.text
    header[row + 1] = { label = vim.trim(field.text:sub(1, column)):gsub(":$", ""),
      project = field.id, column = column, dirty = field.dirty }
    rows[row + 1] = {
      id = "project:" .. field.id, project_field = true, text = field.text,
      block = parent.block, position = parent.position, canonical_row = parent.canonical_row,
      source_line = parent.source_line, annotation_anchor = false,
      segments = { { field.text:sub(1, column), field.dirty and "DiagnosticWarn" or "Title" } },
    }
  end
  document.header = header
  sidebar.schedule(document)
end

function M.load_projects(document)
  if not document.repository or not document.number or not (document.thread or document.local_comment_view) then return end
  projects.load(document, function()
    if not document.active or not vim.api.nvim_buf_is_valid(document.replica.buffer) then return end
    local view = document.thread and document.thread.view or document.local_comment_view
    if view then require("forge.draft_comments").redraw(view) end
    if document.sidebar then
      sidebar.schedule(document)
      if document.thread then
        vim.bo[document.replica.buffer].modified = M.dirty(document) or #document.replies > 0
      end
    end
  end)
end

local function busy(document)
  return document.saving or document.project_saving or document.pending_operation
    or document.confirming or document.comment_running or document.lifecycle_running or document.submission_running
    or document.save_recovering or document.rebinding
end

function M.save_projects(document, done)
  if not projects.dirty(document) then return false end
  if busy(document) then
    document.notice("Wait for the current save to finish")
    return true
  end
  projects.save(document, function(success)
    if document.active then done(success) end
  end)
  return true
end

function M.current(state)
  if state.fault or not state.native then return end
  local cursor = vim.api.nvim_win_get_cursor(0)
  local position = { row = cursor[1] - 1, column = math.min(cursor[2], #vim.api.nvim_get_current_line()) }
  local region = editable.guard_region(state, position, position)
  if not picker.supports(region) then return region end
end

local function value(buffer, anchor)
  return vim.api.nvim_buf_get_text(buffer, anchor.start.row, anchor.start.column,
    anchor.finish.row, anchor.finish.column, {})[1]
end

---Resolve a document from either pane without registering picker previews.
---@param buffer integer
---@return GithubFieldDocument?
function M.document_for(buffer)
  if editors[buffer] then return editors[buffer] end
  if vim.bo[buffer].filetype == "ForgeGithubSidebar" then
    for _, document in pairs(editors) do
      if document.sidebar and document.sidebar.buffer == buffer then return document end
    end
  end
end

---@param document GithubFieldDocument
---@return string
function M.title(document)
  local replica = document.replica
  local native = replica.editable.native
  local anchor = native and native.anchor.title
  if anchor and vim.api.nvim_buf_is_loaded(replica.buffer) then
    local start = anchor.start
    local row = vim.api.nvim_buf_get_lines(replica.buffer, start.row, start.row + 1, false)[1]
    if row then return row:sub(start.column + 1) end
  end
  -- Review mode can show the diff without an editable title.
  for _, field in ipairs(document.fields or {}) do
    if field.region == "title" then return field.text or field.baseline end
  end
  return document.number and "#" .. document.number or "[untitled]"
end

---Stage a picker result or restore a captured draft through the native change observer.
function M.replace(state, region, rows)
  local native = state.native
  local anchor = native.anchor[region]
  local previous = vim.bo[native.buffer].modifiable
  vim.bo[native.buffer].modifiable = true
  state.policy.replacing = region
  local ok, failure = pcall(vim.api.nvim_buf_set_text, native.buffer, anchor.start.row, anchor.start.column,
    anchor.finish.row, anchor.finish.column, rows)
  state.policy.replacing = nil
  vim.bo[native.buffer].modifiable = previous
  if not ok then error(failure) end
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
    local region = M.current(state)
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
    or paste.region ~= M.current(paste.state) then return false end
  local text = table.concat(paste.parts)
  local rows = vim.split(text, "\n", { plain = true })
  if paste.region == "body" or paste.region == "review_summary" or paste.region:match("^comment%-%d+/body$") then
    local markdown = require("github.images").markdown(editors[buffer], rows)
    if markdown then rows = { markdown } end
  end
  return previous(rows, -1)
end)

local function jump(document, direction)
  local state = document.replica.editable
  if not state.native then return end
  local positions = {}
  for _, anchor in pairs(state.native.anchor) do positions[#positions + 1] = anchor.start end
  for row, field in pairs(document.project_rows or {}) do
    positions[#positions + 1] = { row = row, column = field.column }
  end
  if #positions == 0 then return end
  table.sort(positions, function(a, b) return direction * a.row < direction * b.row end)
  local side = document.sidebar
  local line = vim.api.nvim_win_get_cursor(0)[1]
  local row = line - 1
  if side and vim.api.nvim_get_current_buf() == side.buffer then
    local field = side.fields[line]
    row = field and field.source or (side.fields[line - 1] and side.fields[line - 1].source or 0) + 0.5
  end
  local target = positions[1]
  for _, position in ipairs(positions) do
    if direction * (position.row - row) > 0 then target = position break end
  end
  vim.cmd("normal! m'")
  if side then
    for index, field in pairs(side.fields) do
      if field.source == target.row and index == field.row then
        vim.api.nvim_set_current_win(side.window)
        vim.api.nvim_win_set_cursor(side.window, { index, 0 })
        return
      end
    end
    vim.api.nvim_set_current_win(side.main)
  end
  vim.api.nvim_win_set_cursor(0, { target.row + 1, target.column })
end

local function edges(state)
  local region = M.current(state)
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
    return "<CR>"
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

local function can_pick(document)
  if busy(document) or document.save_pending or document.host_lost or document.refreshing or document.resolving then
    document.notice("Wait for GitHub to finish the current operation before editing this field.")
    return false
  end
  return true
end

---Resolve the entire row, including the label and padding before an empty value.
---@param document GithubFieldDocument
---@return boolean
function M.pick(document)
  local replica = document.replica
  local state = replica.editable
  if not state.native or state.fault or state.native.rejecting then return false end
  local window = vim.api.nvim_get_current_win()
  local row = vim.api.nvim_win_get_cursor(window)[1] - 1
  local side = document.sidebar
  local buffer = vim.api.nvim_get_current_buf()
  local position
  if side and buffer == side.buffer then
    local field = side.fields[row + 1]
    if not field then return false end
    row = field.source
    position = { row = field.row, column = 0, width = vim.api.nvim_win_get_width(window) - 2 }
  end
  local project = document.project_rows and document.project_rows[row]
  if project then
    if not can_pick(document) then return true end
    projects.pick(document, project.id, position or { row = row, column = project.column }, function()
      return document.replica == replica and can_pick(document) and M.can_save(document, project.id)
    end)
    return true
  end
  for region, anchor in pairs(state.native.anchor) do
    if picker.supports(region) and anchor.start.row == row then
      if not can_pick(document) then return true end
      local original = value(replica.buffer, anchor)
      local entry = state.region[region]
      local function current()
        if not document.active or document.replica ~= replica or replica.editable ~= state
          or not state.native or state.region[region] ~= entry or state.native.anchor[region] ~= anchor
          or vim.api.nvim_get_current_win() ~= window or vim.api.nvim_get_current_buf() ~= buffer
          or value(replica.buffer, anchor) ~= original then
          warn("Field changed. Open the picker again.")
          return false
        end
        return can_pick(document) and M.can_save(document, region)
      end
      picker.open(document, region, position or anchor.start, original, function(text)
        if text == original or not current() then return end
        if text:find("[\r\n]") or region == "title" and vim.trim(text) == "" then
          warn("Enter a valid single-line value")
          return
        end
        local function apply()
          local view = vim.fn.winsaveview()
          M.replace(state, region, { text })
          vim.fn.winrestview(view)
          vim.bo[replica.buffer].modified = M.dirty(document) or document.replies ~= nil and #document.replies > 0
          sidebar.schedule(document)
          if not state.fault and not state.native.rejecting then document.save_field(region) end
        end
        -- Confirm before staging so declining cannot leave a publishable draft.
        if not M.confirm(document, function() if current() then apply() end end, { region = region, text = text }) then
          apply()
        end
      end)
      return true
    end
  end
  return false
end

---Check a write against the current attachment, including queued paste and repair.
---@param document GithubFieldDocument
---@param selected? string Validate only this field for a picker write.
---@return boolean
function M.can_save(document, selected)
  if document.project_saving then return false end
  local state = document.replica.editable
  if state.fault or not state.native or state.native.rejecting or state.policy and state.policy.pasting then
    warn(state.fault or "Finish the current edit before saving")
    return false
  end
  for region, field in pairs(state.region) do
    if (not selected or selected == region) and field.pending and (region == "title" or region == "status" or region == "base")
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

---Confirm a proposed picker change or all pending assignments on explicit sync.
---@param document GithubFieldDocument
---@param proceed fun()
---@param proposal? {region: string, text: string}
---@return boolean prompted
function M.confirm(document, proceed, proposal)
  if proposal and proposal.region ~= "assignees" and proposal.region ~= "reviewers" then return false end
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
  local regions = proposal and { proposal.region } or { "assignees", "reviewers" }
  for _, region in ipairs(regions) do
    local entry, field = state.region[region], fields[region]
    local anchor = state.native.anchor[region]
    if entry and anchor and (proposal or entry.pending or field and field.dirty) then
      local baseline = field and field.baseline or entry.baseline or value(replica.buffer, anchor)
      local before = members(baseline)
      local after = members(proposal and proposal.text or value(replica.buffer, anchor))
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
    local side = document.sidebar
    if not valid() or vim.api.nvim_get_current_buf() ~= replica.buffer
      and not (side and vim.api.nvim_get_current_buf() == side.buffer) then return finish(false) end
    require("forge.infra.choice_popup").open({
      relative = "editor",
      title = ("Save %s #%d?"):format(name, document.number),
      details = changes,
      options = {
        { key = "y", label = proposal and "Save " .. proposal.region or "Save all changes", value = true },
        { key = "n", label = proposal and "Leave unchanged" or "Keep editing", value = false },
      },
      cancel_keys = { "q", "<Esc>" },
      cancel_label = "Cancel",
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
      restore[#restore + 1] = { region = region, start = anchor.start, text = entry.baseline }
    end
  end
  table.sort(restore, function(a, b) return a.start.row > b.start.row end)
  for _, field in ipairs(restore) do
    M.replace(state, field.region, vim.split(field.text, "\n", { plain = true }))
  end
  if editable.suspend_generated_text(state) then return false end
  if projects.dirty(document) then projects.discard(document) end
  return true
end

---Install cursor ownership and native text editing for a document lifetime.
---@param document GithubFieldDocument
function M.attach(document)
  local replica = document.replica
  local buffer, state = replica.buffer, replica.editable
  local policy = { namespace = replica.namespace, controlled = picker.supports,
    saving = function() return document.saving or document.project_saving or document.save_pending or document.pending_operation end }
  state.policy = policy
  editors[buffer] = document
  if document.staged_images then require("github.images").preview(document, buffer) end
  local group = vim.api.nvim_create_augroup("ForgeGithubFields" .. buffer, { clear = true })
  sidebar.attach(document, group)
  local function listen(events, callback)
    vim.api.nvim_create_autocmd(events, { group = group, buffer = buffer, callback = callback })
  end
  listen("BufWipeout", function()
    editors[buffer] = nil
    if pending and pending.buffer == buffer then pending = nil end
  end)
  local refresh = require("forge.views.harness.tabline").refresh
  listen({ "BufWinEnter", "BufWinLeave", "BufWipeout", "TextChanged" }, vim.schedule_wrap(refresh))
  listen("InsertEnter", function()
    local region = M.current(state)
    if region then policy.lock = { region = region, window = vim.api.nvim_get_current_win() } end
  end)
  listen({ "InsertLeave", "WinLeave", "BufLeave" }, function() policy.lock = nil end)
  listen("ModeChanged", function()
    if not vim.api.nvim_get_mode().mode:match("^[iR]") then policy.lock = nil end
  end)
  listen("CursorMovedI", function()
    local lock = policy.lock
    if lock and (lock.window ~= vim.api.nvim_get_current_win() or lock.region ~= M.current(state)) then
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

---Bind document commands using the common command spec and configured keys.
---@param document GithubFieldDocument
---@param actions table<string, function>
---@return ForgeCommandBindings
function M.bind(document, actions)
  local function move(direction)
    jump(document, direction)
  end
  actions.next_field = function() move(1) end
  actions.previous_field = function() move(-1) end
  local bindings
  actions.help = function()
    local rows = vim.list_extend({}, bindings.binding)
    if document.commands then
      local present = {}
      for _, binding in ipairs(rows) do present[binding.spec.id] = true end
      for _, binding in ipairs(document.commands.binding) do
        if not present[binding.spec.id] then rows[#rows + 1] = binding end
      end
    end
    keymaps.show_bindings_help(rows, "GitHub document")
  end
  document.show_help = actions.help
  document.field_actions = vim.tbl_extend("keep", actions, {
    sync = function() require("forge.review_document").save(document) end,
  })
  bindings = keymaps.bind_commands(document.replica.buffer, "github", specs.view_specs.github, actions)
  return bindings
end

-- Keep sync markers outside the Markdown, picker values and saved text.
local function mark(buffer, row, column)
  vim.api.nvim_buf_set_extmark(buffer, namespace, row, 0, {
    number_hl_group = "DiagnosticWarn", virt_text = { { column and "*" or " *", "DiagnosticWarn" } },
    virt_text_win_col = column, priority = 250,
  })
end

---Style only the changed field.
---@param document GithubFieldDocument
---@return boolean
function M.dirty(document)
  local replica = document.replica
  local state = replica.editable
  if not state.native or state.native.rejecting then return vim.bo[replica.buffer].modified end
  local modified = projects.dirty(document) or document.project_saving == true
  vim.api.nvim_buf_clear_namespace(replica.buffer, namespace, 0, -1)
  local dirty = {}
  for _, field in ipairs(document.fields or {}) do
    if field.dirty or field.uncertain then dirty[field.region] = true end
  end
  for region, comment in pairs(document.comment_by_region or {}) do
    if comment.dirty or comment.uncertain then dirty[region] = true end
  end
  for region, entry in pairs(state.region) do
    if entry.pending then dirty[region] = true end
  end
  if not vim.deep_equal(document.unsynced, dirty) then
    document.unsynced = dirty
    if document.sidebar then sidebar.schedule(document) end
  end
  modified = modified or next(dirty) ~= nil
  for region, anchor in pairs(state.native.anchor) do
    local summary = region == "review_summary" and document.draft and type(document.draft.summary) == "string"
      and document.draft.summary ~= ""
    if dirty[region] or summary then
      local row = region == "body" and math.max(0, anchor.start.row - 1) or anchor.start.row
      mark(replica.buffer, row)
    end
  end
  for row, field in pairs(document.project_rows or {}) do
    if field.dirty then mark(replica.buffer, row) end
  end
  for region, row in pairs(document.message_rows or {}) do
    if dirty[region] and not state.native.anchor[region] then mark(replica.buffer, row) end
  end
  local view = document.thread and document.thread.view or document.local_comment_view
  for _, range in ipairs(view and view.range_list or {}) do
    local item = range.annotation
    if dirty[item.id] or item.local_reply or item.original_body or item.draft then
      -- Reuse the padding inside the left edge, including on a full first row.
      mark(replica.buffer, range.first_row, require("forge.render.comment_box").margin(view.standalone) + 1)
    end
  end
  return modified or state.fault ~= nil or document.saving ~= nil and document.saving ~= false
end

return M
