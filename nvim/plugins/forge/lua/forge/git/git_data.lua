--- Parses unified diffs, orders hunks, and computes syntax highlighting.

local git_provider = require("forge.git.git_provider")
local syntax_engine = require("forge.render.syntax_engine")
local paths = require("forge.infra.paths")

--- Resolve the init module lazily so git data ops can reach the shared notify/filetype seams and
--- orchestrator state without a load-time circular require.
local util = require("forge.infra.util")
local notifications = require("forge.infra.notifications")
local trace = require("forge.infra.perf_trace")
local session = require("forge.session")

local M = {}

---@param line string
---@return string? status
---@return string? file
---@return string? original_file
local function parse_name_status_line(line)
  local parts = vim.split(line, "\t", { plain = true })
  local status = parts[1]
  local file = parts[2]
  local original_file = nil
  if status and (status:sub(1, 1) == "R" or status:sub(1, 1) == "C") then
    original_file = file
    file = parts[3] or file
  end
  if status and file then
    return status, file, original_file
  end
  status, file = line:match("^(%S+)%s+(.+)$")
  return status, file
end

---@param status string?
---@return boolean
local function git_status_is_added(status)
  if type(status) ~= "string" then return false end
  local status_kind = status:sub(1, 1)
  return status_kind == "A" or status_kind == "C"
end

---@param status string?
---@return boolean
local function git_status_is_deleted(status)
  return type(status) == "string" and status:sub(1, 1) == "D"
end

---@param file ForgeStatusFile
---@return boolean
local function status_file_is_deleted(file)
  local status = type(file.git_status) == "string" and file.git_status or file.status
  status = type(status) == "string" and status:lower() or ""
  return status:sub(1, 1) == "d" or status == "deleted" or status == "removed"
end

---@param status string?
---@return boolean
local function git_status_is_renamed(status)
  return type(status) == "string" and status:sub(1, 1) == "R"
end

--- Resolves the file status label and highlight group for a status file record.
---@param file ForgeStatusFile Status file record.
---@return string label Human-readable change label (`"New"`, `"Removed"`, or `"Modified"`).
---@return string hl_group Highlight group name for the badge.
function M._status_file_change_label(file)
  local status = type(file.git_status) == "string" and file.git_status or file.status
  status = type(status) == "string" and status:lower() or ""
  if file.untracked or status:sub(1, 1) == "a" or status == "added" or status == "new" then
    return "New", "ForgeStatusFileNew"
  end
  if status_file_is_deleted(file) then
    return "Removed", "ForgeStatusFileDeleted"
  end
  return "Modified", "ForgeStatusFileModified"
end

---@class ForgeStatusFileStatSegment
---@field start_col integer
---@field end_col integer
---@field hl_group string

--- Formats added and removed line count text and highlight column intervals for a file header.
---@param file ForgeStatusFile Status file record.
---@return string text Formatted stats string (e.g. `"+10 -5"` or `"new"`).
---@return ForgeStatusFileStatSegment[] segments Highlight spans mapping columns to groups.
function M._status_file_stat_text_and_segments(file)
  if file.untracked then
    return "new", {
      { start_col = 0, end_col = 3, hl_group = "Comment" },
    }
  end

  local added_text = ("+%d"):format(file.added or 0)
  local removed_text = ("-%d"):format(file.removed or 0)
  return added_text .. " " .. removed_text, {
    { start_col = 0, end_col = #added_text, hl_group = "ForgeAddRange" },
    { start_col = #added_text + 1, end_col = #added_text + 1 + #removed_text, hl_group = "ForgeDeleteRange" },
  }
end

-- Parse unified diff output into structured file/hunk data
---@param diff_output string
---@param staged boolean
---@return ForgeHunk[] hunks
local function parse_diff(diff_output, staged)
  local hunks = {}
  local lines = vim.split(diff_output, "\n", { plain = true })
  local file_header = {} ---@type string[]
  local current_file = nil
  local current_hunk_lines = nil ---@type string[]?
  local current_hunk_start = nil ---@type number?
  local current_hunk_context = nil ---@type string?
  local current_hunk_old_remaining = 0
  local current_hunk_new_remaining = 0
  local current_hunk_complete = false

  local function flush_hunk()
    if current_file and current_hunk_lines and current_hunk_start then
      local full_diff = vim.list_extend(vim.deepcopy(file_header), current_hunk_lines)
      local a, r = util.count_stats(table.concat(current_hunk_lines, "\n"))
      -- Find the first actual changed line (skip leading context lines)
      -- to jump to the change, not the context before it
      local change_offset = 0
      for i = 2, #current_hunk_lines do -- skip the @@ header at index 1
        local first = current_hunk_lines[i]:sub(1, 1)
        if first == "+" or first == "-" then
          break
        end
        change_offset = change_offset + 1
      end
      hunks[#hunks + 1] = {
        file = current_file,
        pos = current_hunk_start + change_offset,
        context = current_hunk_context,
        diff = table.concat(full_diff, "\n"),
        staged = staged,
        added = a,
        removed = r,
      }
    end
    current_hunk_lines = nil
    current_hunk_start = nil
    current_hunk_context = nil
    current_hunk_old_remaining = 0
    current_hunk_new_remaining = 0
    current_hunk_complete = false
  end

  ---@param line string
  ---@return integer? old_start
  ---@return integer old_count
  ---@return integer? new_start
  ---@return integer new_count
  ---@return string? context
  local function parse_hunk_header(line)
    local old_start, old_count, new_start, new_count, context = line:match("^@@ %-(%d+),?(%d*) %+(%d+),?(%d*) @@ ?(.*)")
    return tonumber(old_start),
      old_count == "" and 1 or tonumber(old_count) or 1,
      tonumber(new_start),
      new_count == "" and 1 or tonumber(new_count) or 1,
      context
  end

  ---@param line string
  local function add_hunk_body_line(line)
    if current_hunk_complete then
      if line:find("^\\") then
        current_hunk_lines[#current_hunk_lines + 1] = line
      else
        flush_hunk()
      end
      return
    end

    local prefix = line:sub(1, 1)
    if not (prefix == " " or prefix == "+" or prefix == "-" or prefix == "\\") then
      flush_hunk()
      return
    end

    current_hunk_lines[#current_hunk_lines + 1] = line
    if prefix == " " then
      current_hunk_old_remaining = current_hunk_old_remaining - 1
      current_hunk_new_remaining = current_hunk_new_remaining - 1
    elseif prefix == "-" then
      current_hunk_old_remaining = current_hunk_old_remaining - 1
    elseif prefix == "+" then
      current_hunk_new_remaining = current_hunk_new_remaining - 1
    end
    current_hunk_complete = current_hunk_old_remaining <= 0 and current_hunk_new_remaining <= 0
  end

  for _, line in ipairs(lines) do
    if line:find("^diff ") then
      flush_hunk()
      file_header = { line }
      current_file = nil
    elseif line:find("^%-%-%- ") or line:find("^%+%+%+ ") or line:find("^index ")
        or line:find("^new file") or line:find("^deleted file")
        or line:find("^rename ") or line:find("^similarity")
        or line:find("^old mode") or line:find("^new mode") then
      file_header[#file_header + 1] = line
      if line:find("^%+%+%+ b/") then
        current_file = line:sub(7) -- strip "+++ b/"
      elseif line:find("^%+%+%+ /dev/null") and current_file == nil then
        -- deleted file: get name from --- a/
        -- will be set from the --- line
      elseif line:find("^%-%-%- a/") and current_file == nil then
        current_file = line:sub(7) -- strip "--- a/"
      end
    elseif line:find("^@@") then
      flush_hunk()
      local _, old_count, new_start, new_count, context = parse_hunk_header(line)
      current_hunk_start = tonumber(new_start) or 1
      current_hunk_context = (context and context ~= "") and context or nil
      current_hunk_lines = { line }
      current_hunk_old_remaining = old_count
      current_hunk_new_remaining = new_count
      current_hunk_complete = current_hunk_old_remaining <= 0 and current_hunk_new_remaining <= 0
    elseif current_hunk_lines then
      add_hunk_body_line(line)
    end
  end
  flush_hunk()

  return hunks
end

--- Run one path-scoped Git diff and return parsed hunks.
---@param cwd string
---@param staged boolean
---@param filename? string absolute file path
---@param cb fun(hunks: ForgeHunk[])
local function get_hunks_async(cwd, staged, filename, cb)
  local args = git_provider.git_diff_command(cwd, staged and { "--cached" } or nil)
  if filename then
    local relpath, relative_error = paths.repo_relative(filename, cwd)
    if not relpath then
      notifications.error(relative_error or ("Unable to resolve %s from Git root"):format(filename))
      cb({})
      return
    end
    vim.list_extend(args, { "--", relpath })
  end
  git_provider.systemlist_async(args, function(result, code)
    if code ~= 0 then
      cb({})
      return
    end
    cb(parse_diff(table.concat(result, "\n"), staged))
  end)
end

--- Order a single file's hunks by line position and split out the diff
--- patches and their matching staged flags. Keeping line order means a hunk
--- stays put when staged/unstaged — it only folds, never jumps to the end of
--- the file (unstaged and staged hunks would otherwise group separately).
---@param hunks ForgeHunk[] hunks for one file, each with .pos, .staged, .diff
---@return string[] diffs, boolean[] staged_flags
local function order_file_hunks(hunks)
  table.sort(hunks, function(a, b)
    if a.pos ~= b.pos then
      return a.pos < b.pos
    end
    -- Same position: show the unstaged hunk before the staged one
    return not a.staged and b.staged
  end)
  local diffs, flags = {}, {}
  for _, hunk in ipairs(hunks) do
    if hunk.diff then
      diffs[#diffs + 1] = hunk.diff
      flags[#flags + 1] = hunk.staged
    end
  end
  return diffs, flags
end

--- Fetch one file's hunks (unstaged + staged) from git, ordered by line
--- position. Returns the combined diff text and per-hunk staged flags, or
--- (nil, nil) when the file has no hunks.
---@param cwd string git root
---@param filename string absolute path
---@param cb fun(diff_text?: string, staged_flags?: boolean[])
local function file_diff_and_flags_async(cwd, filename, cb)
  local norm = vim.fs.normalize(filename)
  local hunks = {}
  local pending = 2
  for _, staged in ipairs({ false, true }) do
    get_hunks_async(cwd, staged, filename, function(result)
      for _, hunk in ipairs(result) do
      if vim.fs.normalize(paths.repo_file_path(cwd, hunk.file)) == norm then
        hunks[#hunks + 1] = hunk
      end
    end
      pending = pending - 1
      if pending > 0 then return end
      local diffs, flags = order_file_hunks(hunks)
      if #diffs == 0 then
        cb(nil, nil)
        return
      end
      cb(table.concat(diffs, "\n"), flags)
    end)
  end
end

--- Asynchronously parses and resolves Tree-sitter syntax highlighting data for a source file.
---@param filename string Absolute path to the source file.
---@param cb fun(syntax?: ForgeTreeSitterSyntax) Callback receiving parsed Tree-sitter syntax tree.
function M.compute_file_syntax_async(filename, cb)
  return trace.span("treesitter.compute_file_syntax_async", session.status and session.status.buf or nil, {
    file = filename,
  }, function()
    local buf = syntax_engine.treesitter_source_buffer(filename)
    if not buf then
      cb(nil)
      return
    end

    local ft = syntax_engine.syntax_buffer_filetype(buf, filename)
    local lang = vim.treesitter.language.get_lang(ft)
    if not lang then
      cb(nil)
      return
    end

    local highlight_ok, highlight_query = pcall(vim.treesitter.query.get, lang, "highlights")
    if not highlight_ok then highlight_query = nil end

    local parser_ok, parser = trace.span("treesitter.compute_file_syntax_async.get_parser", session.status and session.status.buf or nil, {
      file = filename,
      lang = lang,
    }, function()
      return pcall(vim.treesitter.get_parser, buf, lang)
    end)
    if not parser_ok or not parser then
      cb(nil)
      return
    end

    local line_count = math.max(vim.api.nvim_buf_line_count(buf), 1)
    local done = false
    local function finish(trees)
      if done then return end
      done = true
      local tree = type(trees) == "table" and trees[1] or nil
      if not tree then
        cb(nil)
        return
      end
      cb({
        buf = buf,
        tree = tree,
        highlight_query = highlight_query,
      })
    end

    local parse_ok, parsed = trace.span("treesitter.compute_file_syntax_async.parse_call", session.status and session.status.buf or nil, {
      file = filename,
      lang = lang,
      source_line_count = line_count,
    }, function()
      return pcall(function()
        return parser:parse({ 0, 0, line_count, 0 }, function(first, second)
          local trees = type(first) == "table" and first or second
          vim.schedule(function()
            finish(trees)
          end)
        end)
      end)
    end)
    if not parse_ok then
      cb(nil)
    elseif parsed then
      vim.schedule(function()
        finish(parsed)
      end)
    end
  end)
end

--- Asynchronously computes Tree-sitter syntax highlighting information for diff content lines.
---@param filename string File path used for filetype detection.
---@param lines string[] Array of code lines to highlight.
---@param cb fun(syntax?: ForgeTreeSitterSyntax) Callback receiving parsed Tree-sitter syntax data.
function M.compute_diff_syntax_async(filename, lines, cb)
  return trace.span("treesitter.compute_diff_syntax_async", session.status and session.status.buf or nil, {
    file = filename,
    source_line_count = #lines,
  }, function()
    if #lines == 0 then
      cb(nil)
      return
    end

    local ft = util.detect_filetype(filename, lines)
    local lang = vim.treesitter.language.get_lang(ft)
    if not lang then
      cb(nil)
      return
    end

    local highlight_ok, highlight_query = pcall(vim.treesitter.query.get, lang, "highlights")
    if not highlight_ok then highlight_query = nil end

    local buf = vim.api.nvim_create_buf(false, true)
    vim.bo[buf].bufhidden = "wipe"
    vim.bo[buf].buftype = "nofile"
    vim.bo[buf].swapfile = false
    syntax_engine.mark_syntax_scratch_buffer(buf, ft)
    trace.span("treesitter.compute_diff_syntax_async.set_lines", session.status and session.status.buf or nil, {
      file = filename,
      lang = lang,
      source_line_count = #lines,
    }, function()
      vim.api.nvim_buf_set_lines(buf, 0, -1, false, lines)
    end)

    local parser_ok, parser = trace.span("treesitter.compute_diff_syntax_async.get_parser", session.status and session.status.buf or nil, {
      file = filename,
      lang = lang,
    }, function()
      return pcall(vim.treesitter.get_parser, buf, lang)
    end)
    if not parser_ok or not parser then
      pcall(vim.api.nvim_buf_delete, buf, { force = true })
      cb(nil)
      return
    end

    local line_count = math.max(vim.api.nvim_buf_line_count(buf), 1)
    local done = false
    local function finish(trees)
      if done then return end
      done = true
      local tree = type(trees) == "table" and trees[1] or nil
      if not tree then
        pcall(vim.api.nvim_buf_delete, buf, { force = true })
        cb(nil)
        return
      end
      cb({
        buf = buf,
        tree = tree,
        highlight_query = highlight_query,
      })
    end

    local parse_ok, parsed = trace.span("treesitter.compute_diff_syntax_async.parse_call", session.status and session.status.buf or nil, {
      file = filename,
      lang = lang,
      source_line_count = line_count,
    }, function()
      return pcall(function()
        return parser:parse({ 0, 0, line_count, 0 }, function(first, second)
          local trees = type(first) == "table" and first or second
          vim.schedule(function()
            finish(trees)
          end)
        end)
      end)
    end)
    if not parse_ok then
      pcall(vim.api.nvim_buf_delete, buf, { force = true })
      cb(nil)
    elseif parsed then
      vim.schedule(function()
        finish(parsed)
      end)
    end
  end)
end

-- Expose the bare-local git data builders that init and other modules call by name.
M._parse_diff = parse_diff
M._order_file_hunks = order_file_hunks
M._file_diff_and_flags_async = file_diff_and_flags_async
M._parse_name_status_line = parse_name_status_line
M._git_status_is_added = git_status_is_added
M._git_status_is_deleted = git_status_is_deleted
M._status_file_is_deleted = status_file_is_deleted
M._git_status_is_renamed = git_status_is_renamed

return M
