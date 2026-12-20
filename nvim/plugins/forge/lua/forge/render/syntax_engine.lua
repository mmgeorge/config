--- Computes whole-file and diff syntax segments and schedules prewarming.
---@class ForgeSyntaxEngineModule
local M = {}

local config = require("forge.infra.config")
local notifications = require("forge.infra.notifications")
local diff_parse = require("forge.render.diff_parse")

local util = require("forge.infra.util")
-- git_data requires syntax_engine back, so this edge stays lazy to avoid a load-time cycle.
local function git_data() return require("forge.git.git_data") end
local trace = require("forge.infra.perf_trace")
local session = require("forge.session")

-- Seams to init-owned helpers the syntax engine shares.
local parse_unified_diff = diff_parse.parse_unified_diff
local parse_hunk_body = diff_parse.parse_hunk_body
local loaded_file_buffer = util.loaded_file_buffer
local file_contains_nul = util.file_contains_nul
local lines_contain_nul = util.lines_contain_nul
local function status_diff_hunks_for_file(file) return file and (file.hunks or file.diff_hunks) or {} end
local detect_filetype = util.detect_filetype
local function notify_error(message, title) return notifications.error(message, title) end

-- Cache file syntax, diff syntax by side and digest, and source buffers.
local ts_syntax_cache = {}
local ts_diff_syntax_cache = {}
local ts_source_bufs = {}

--- Clears the per-diff-side syntax cache, forcing reparsing.
function M.clear_diff_syntax_cache()
  ts_diff_syntax_cache = {}
end

--- Retrieves the cached file syntax state table for a given filename.
---@param filename string Target file path.
---@return ForgeTreeSitterSyntax|table? syntax Cached syntax state record or pending table.
function M.file_syntax_cache_entry(filename)
  return ts_syntax_cache[filename]
end

--- Reads the source text lines for a file from loaded buffers or disk.
---@param filename string Target file path.
---@return string[]? lines Array of file line strings, or nil on binary/read error.
local function file_source_lines(filename)
  return trace.span("source.file_lines", session.status and session.status.buf or nil, {
    file = filename,
  }, function()
    if file_contains_nul(filename) then return nil end
    local loaded = loaded_file_buffer(filename)
    if loaded then
      if vim.bo[loaded].binary then return nil end
      return vim.api.nvim_buf_get_lines(loaded, 0, -1, false)
    end
    local read_ok, lines = pcall(vim.fn.readfile, filename)
    if not read_ok or type(lines) ~= "table" then return nil end
    if lines_contain_nul(lines) then return nil end
    return lines
  end)
end

--- Marks a scratch buffer as a syntax-only parser source without triggering autocmds.
---@param buf integer Target buffer number.
---@param filetype string Buffer filetype string.
local function mark_syntax_scratch_buffer(buf, filetype)
  vim.b[buf].forge_syntax_scratch = true
  vim.b[buf].forge_syntax_filetype = filetype or ""
end

--- Resolves the syntax filetype for a buffer without relying on FileType autocmd state.
---@param buf integer Target buffer number.
---@param filename string Fallback filename for filetype detection.
---@return string filetype Detected filetype string.
local function syntax_buffer_filetype(buf, filename)
  local filetype = vim.b[buf].forge_syntax_filetype
  if type(filetype) == "string" and filetype ~= "" then return filetype end

  filetype = vim.bo[buf].filetype
  if filetype ~= "" then return filetype end

  return detect_filetype(filename)
end

--- Creates or retrieves a hidden scratch buffer populated with a file's content for Tree-sitter parsing.
---@param filename string Target file path.
---@return integer? buf Valid buffer handle, or nil if unreadable.
local function treesitter_source_buffer(filename)
  return trace.span("treesitter.source_buffer", session.status and session.status.buf or nil, {
    file = filename,
  }, function()
    if file_contains_nul(filename) then return nil end
    local loaded = loaded_file_buffer(filename)
    if loaded then
      if vim.bo[loaded].binary then return nil end
      return loaded
    end

    ts_source_bufs = ts_source_bufs or {}
    local cached = ts_source_bufs[filename]
    if cached and vim.api.nvim_buf_is_valid(cached) then return cached end

    local lines = file_source_lines(filename)
    if not lines then return nil end

    local buf = vim.api.nvim_create_buf(false, true)
    vim.bo[buf].bufhidden = "wipe"
    vim.bo[buf].buftype = "nofile"
    vim.bo[buf].swapfile = false
    trace.span("treesitter.source_buffer.set_lines", session.status and session.status.buf or nil, {
      file = filename,
      source_line_count = #lines,
    }, function()
      vim.api.nvim_buf_set_lines(buf, 0, -1, false, lines)
    end)
    mark_syntax_scratch_buffer(buf, detect_filetype(filename, lines))
    ts_source_bufs[filename] = buf
    return buf
  end)
end

--- Wipes all temporary scratch source buffers and clears active Tree-sitter syntax caches.
local function clear_treesitter_source_buffers()
  for _, buf in pairs(ts_source_bufs or {}) do
    if vim.api.nvim_buf_is_valid(buf) then
      pcall(vim.api.nvim_buf_delete, buf, { force = true })
    end
  end
  for _, cached in pairs(ts_diff_syntax_cache or {}) do
    if type(cached) == "table" and cached.buf and vim.api.nvim_buf_is_valid(cached.buf) then
      pcall(vim.api.nvim_buf_delete, cached.buf, { force = true })
    end
  end
  ts_source_bufs = {}
  ts_syntax_cache = {}
  ts_diff_syntax_cache = {}
end

--- Splits a line of code into contiguous highlight text segments using Tree-sitter query captures.
---@param buf integer Source buffer number.
---@param tree any Parsed Tree-sitter tree instance.
---@param query any? Highlight query instance.
---@param row integer Zero-based row index.
---@param text string Line text string.
---@return table[] segments Array of `{ text = string, hl_group = string? }` segment tables.
local function treesitter_line_segments(buf, tree, query, row, text)
  local segments = {}
  if text == "" then return segments end
  if not query then
    return { { text = text } }
  end

  local ranges = {}
  local ok = pcall(function()
    for id, node in query:iter_captures(tree:root(), buf, row, row + 1) do
      local capture = query.captures[id]
      if capture and capture ~= "" then
        local start_row, start_col, end_row, end_col = node:range()
        if start_row <= row and end_row >= row then
          local range_start = start_row == row and start_col or 0
          local range_end = end_row == row and end_col or #text
          if range_end > range_start then
            ranges[#ranges + 1] = {
              start_col = math.max(range_start, 0),
              end_col = math.min(range_end, #text),
              hl_group = "@" .. capture,
            }
          end
        end
      end
    end
  end)
  if not ok or #ranges == 0 then
    return { { text = text } }
  end

  local segment_start = 1
  local current_hl = nil
  for col = 0, #text - 1 do
    local char = text:sub(col + 1, col + 1)
    local hl_group = nil
    if not char:match("%s") then
      for _, range in ipairs(ranges) do
        if col >= range.start_col and col < range.end_col then
          hl_group = range.hl_group
        end
      end
    end
    if col == 0 then
      current_hl = hl_group
    elseif hl_group ~= current_hl then
      segments[#segments + 1] = {
        text = text:sub(segment_start, col),
        hl_group = current_hl,
      }
      segment_start = col + 1
      current_hl = hl_group
    end
  end

  segments[#segments + 1] = {
    text = text:sub(segment_start),
    hl_group = current_hl,
  }
  return segments
end

--- Retrieves or asynchronously computes whole-file Tree-sitter syntax highlighting state.
---@param filename string Target file path.
---@param callback_key string Unique cache key for listener callback registration.
---@param on_update fun(syntax: ForgeTreeSitterSyntax?)? Async callback triggered upon computation completion.
---@return ForgeTreeSitterSyntax? syntax Cached syntax state if ready, or nil if pending.
---@return boolean pending True if async computation is in progress.
local function cached_file_syntax(filename, callback_key, on_update)
  local status_buf = session.status and session.status.buf or nil
  return trace.span("syntax.cached_file_syntax", status_buf, {
    file = filename,
    callback_key = callback_key,
  }, function()
    ts_syntax_cache = ts_syntax_cache or {}
    local cached = ts_syntax_cache[filename]
    if cached == false then return nil, false end
    if type(cached) == "table" and not cached.pending then return cached, false end
    if type(cached) == "table" and cached.pending then
      if on_update then cached.callbacks[callback_key] = on_update end
      return nil, true
    end

    ts_syntax_cache[filename] = {
      pending = true,
      callbacks = on_update and { [callback_key] = on_update } or {},
    }
    trace.span("syntax.cached_file_syntax.compute", status_buf, {
      file = filename,
      callback_key = callback_key,
    }, function()
      git_data().compute_file_syntax_async(filename, function(syntax)
        local pending = ts_syntax_cache and ts_syntax_cache[filename]
        local callbacks = type(pending) == "table" and pending.callbacks or {}
        ts_syntax_cache[filename] = syntax or false
        for _, callback in pairs(callbacks) do
          local ok, err = pcall(callback, syntax)
          if not ok then notify_error("Tree-sitter syntax update failed: " .. tostring(err)) end
        end
      end)
    end)
    return nil, true
  end)
end

--- Extracts old or new revision source lines from diff text for patch syntax highlighting.
---@param diff_text string Unified diff text string.
---@param side "old"|"new" Side descriptor.
---@return string[] lines Array of extracted source lines.
local function diff_syntax_source_lines(diff_text, side)
  return trace.span("syntax.diff_source_lines", session.status and session.status.buf or nil, {
    side = side,
    diff_len = #(diff_text or ""),
  }, function()
    local lines = {}
    for _, block in ipairs(parse_unified_diff(diff_text)) do
      for _, hunk in ipairs(block.hunks) do
        local parsed_hunk = parse_hunk_body(hunk)
        for _, parsed_line in ipairs(parsed_hunk.lines) do
          if parsed_line.prefix == " "
            or (side == "old" and parsed_line.prefix == "-")
            or (side == "new" and parsed_line.prefix == "+") then
            lines[#lines + 1] = parsed_line.code
          end
        end
      end
    end
    return lines
  end)
end

--- Retrieves or asynchronously computes Tree-sitter syntax highlighting state for a single diff side.
---@param filename string Target file path.
---@param diff_text string Unified diff text string.
---@param side "old"|"new" Diff side descriptor.
---@param callback_key string Unique listener registration key.
---@param on_update fun(syntax: ForgeTreeSitterSyntax?)? Async completion callback.
---@return ForgeTreeSitterSyntax? syntax Cached syntax state if ready, or nil if pending.
---@return boolean pending True if asynchronous computation is in progress.
local function cached_diff_syntax(filename, diff_text, side, callback_key, on_update)
  local status_buf = session.status and session.status.buf or nil
  return trace.span("syntax.cached_diff_syntax", status_buf, {
    file = filename,
    side = side,
    callback_key = callback_key,
    diff_len = #(diff_text or ""),
  }, function()
    ts_diff_syntax_cache = ts_diff_syntax_cache or {}
    local cache_root = ts_diff_syntax_cache
    local scope = filename .. "\0" .. side
    local source_cache = cache_root[scope]
    if not source_cache then source_cache = {} cache_root[scope] = source_cache end
    local cache_key = diff_text or ""
    local cached = source_cache[cache_key]
    if cached == false then return nil, false end
    if type(cached) == "table" and not cached.pending then return cached, false end
    if type(cached) == "table" and cached.pending then
      if on_update then cached.callbacks[callback_key] = on_update end
      return nil, true
    end

    local lines = trace.span("syntax.cached_diff_syntax.source_lines", status_buf, {
      file = filename,
      side = side,
      diff_len = #(diff_text or ""),
    }, function()
      return diff_syntax_source_lines(diff_text, side)
    end)
    if #lines == 0 then return nil, false end
    source_cache[cache_key] = {
      pending = true,
      callbacks = on_update and { [callback_key] = on_update } or {},
    }
    trace.span("syntax.cached_diff_syntax.compute", status_buf, {
      file = filename,
      side = side,
      callback_key = callback_key,
      source_line_count = #lines,
    }, function()
      git_data().compute_diff_syntax_async(filename, lines, function(syntax)
        if ts_diff_syntax_cache ~= cache_root then return end
        local pending = ts_diff_syntax_cache and source_cache[cache_key]
        local callbacks = type(pending) == "table" and pending.callbacks or {}
        source_cache[cache_key] = syntax or false
        for _, callback in pairs(callbacks) do
          local ok, err = pcall(callback, syntax)
          if not ok then notify_error("Tree-sitter diff syntax update failed: " .. tostring(err)) end
        end
      end)
    end)
    return nil, true
  end)
end

--- Reconstructs old file source lines by reversing diff changes against working tree lines.
---@param filename string Target file path.
---@param diff_text string Unified diff text string.
---@return string[]? lines Array of reconstructed old source lines, or nil if patches fail to apply.
local function old_file_syntax_source_lines(filename, diff_text)
  return trace.span("syntax.old_file_source_lines", session.status and session.status.buf or nil, {
    file = filename,
    diff_len = #(diff_text or ""),
  }, function()
    local lines = file_source_lines(filename)
    if not lines then return nil end

    local hunks = {}
    trace.span("syntax.old_file_source_lines.parse", session.status and session.status.buf or nil, {
      file = filename,
      diff_len = #(diff_text or ""),
    }, function()
      for _, block in ipairs(parse_unified_diff(diff_text)) do
        for _, hunk in ipairs(block.hunks) do
          hunks[#hunks + 1] = parse_hunk_body(hunk, { preserve_trailing_blank = true })
        end
      end
    end)
    if #hunks == 0 then return nil end

    local old_lines = vim.deepcopy(lines)
    local rewrite_ok = trace.span("syntax.old_file_source_lines.rewrite", session.status and session.status.buf or nil, {
      file = filename,
      source_line_count = #lines,
      hunk_count = #hunks,
    }, function()
      for hunk_index = #hunks, 1, -1 do
        local hunk = hunks[hunk_index]
        local replacement = {}
        for _, parsed_line in ipairs(hunk.lines) do
          if parsed_line.prefix == " " or parsed_line.prefix == "-" then
            replacement[#replacement + 1] = parsed_line.code
          end
        end

        local start_index = math.max(tonumber(hunk.new_start) or 1, 1)
        local remove_count = math.max(tonumber(hunk.new_count) or 0, 0)
        if start_index > #old_lines + 1 then return false end
        if remove_count > 0 and (start_index + remove_count - 1) > #old_lines then return false end
        for _ = 1, remove_count do
          if start_index <= #old_lines then
            table.remove(old_lines, start_index)
          end
        end
        for replacement_index = #replacement, 1, -1 do
          table.insert(old_lines, start_index, replacement[replacement_index])
        end
      end
      return true
    end)
    if not rewrite_ok then return nil end

    return old_lines
  end)
end

--- Verifies whether added and context diff lines match current working tree file contents.
---@param filename string Target file path.
---@param diff_text string Unified diff text string.
---@return boolean matches True if current file content matches the diff's new side.
local function diff_new_side_matches_file(filename, diff_text)
  return trace.span("syntax.diff_new_side_matches_file", session.status and session.status.buf or nil, {
    file = filename,
    diff_len = #(diff_text or ""),
  }, function()
    local lines = file_source_lines(filename)
    if not lines then return false end

    for _, block in ipairs(parse_unified_diff(diff_text)) do
      for _, hunk in ipairs(block.hunks) do
        local parsed_hunk = parse_hunk_body(hunk, { preserve_trailing_blank = true })
        local expected = {}
        for _, parsed_line in ipairs(parsed_hunk.lines) do
          if parsed_line.prefix == " " or parsed_line.prefix == "+" then
            expected[#expected + 1] = parsed_line.code
          end
        end
        local start_index = math.max(tonumber(parsed_hunk.new_start) or 1, 1)
        if start_index > #lines + 1 then return false end
        if #expected > 0 and (start_index + #expected - 1) > #lines then return false end
        for offset, expected_line in ipairs(expected) do
          if lines[start_index + offset - 1] ~= expected_line then return false end
        end
      end
    end

    return true
  end)
end

--- Computes or retrieves syntax highlighting state for reconstructed old-side file text.
---@param filename string Target file path.
---@param diff_text string Unified diff text string.
---@param callback_key string Unique listener registration key.
---@param on_update fun(syntax: ForgeTreeSitterSyntax?)? Async completion callback.
---@return ForgeTreeSitterSyntax? syntax Cached syntax state if ready, or nil if pending.
---@return boolean pending True if asynchronous computation is in progress.
local function cached_old_file_syntax(filename, diff_text, callback_key, on_update)
  local status_buf = session.status and session.status.buf or nil
  return trace.span("syntax.cached_old_file_syntax", status_buf, {
    file = filename,
    callback_key = callback_key,
    diff_len = #(diff_text or ""),
  }, function()
    ts_diff_syntax_cache = ts_diff_syntax_cache or {}
    local cache_root = ts_diff_syntax_cache
    local scope = filename .. "\0" .. "old-file"
    local source_cache = cache_root[scope]
    if not source_cache then source_cache = {} cache_root[scope] = source_cache end
    local cache_key = diff_text or ""
    local cached = source_cache[cache_key]
    if cached == false then return nil, false end
    if type(cached) == "table" and not cached.pending then return cached, false end
    if type(cached) == "table" and cached.pending then
      if on_update then cached.callbacks[callback_key] = on_update end
      return nil, true
    end

    local lines = trace.span("syntax.cached_old_file_syntax.source_lines", status_buf, {
      file = filename,
      diff_len = #(diff_text or ""),
    }, function()
      return old_file_syntax_source_lines(filename, diff_text)
    end)
    if not lines or #lines == 0 then return nil, false end
    source_cache[cache_key] = {
      pending = true,
      callbacks = on_update and { [callback_key] = on_update } or {},
    }
    trace.span("syntax.cached_old_file_syntax.compute", status_buf, {
      file = filename,
      callback_key = callback_key,
      source_line_count = #lines,
    }, function()
      git_data().compute_diff_syntax_async(filename, lines, function(syntax)
        if ts_diff_syntax_cache ~= cache_root then return end
        local pending = ts_diff_syntax_cache and source_cache[cache_key]
        local callbacks = type(pending) == "table" and pending.callbacks or {}
        source_cache[cache_key] = syntax or false
        for _, callback in pairs(callbacks) do
          local ok, err = pcall(callback, syntax)
          if not ok then notify_error("Tree-sitter old file syntax update failed: " .. tostring(err)) end
        end
      end)
    end)
    return nil, true
  end)
end

--- Determines whether diff syntax highlighting should parse against full file sources.
---@param hunk_staged boolean|boolean[]? Staged flag or array of staged flags per hunk.
---@param opts? table Optional rendering options.
---@return boolean use_file True if file-level syntax should be utilized.
local function diff_uses_file_syntax(hunk_staged, opts)
  opts = opts or {}
  if opts.syntax_source == "file" then return true end
  if opts.syntax_source == "diff" then return false end
  for _, staged in ipairs(type(hunk_staged) == "table" and hunk_staged or {}) do
    if staged then return false end
  end
  return true
end

--- Proactively initiates Tree-sitter parsing for old and new sides of a diff hunk.
---@param filename string Target file path.
---@param diff_text string Unified diff text string.
---@param hunk_staged boolean[]? Array of staged flags per hunk.
---@param callback_key string Unique listener registration key.
---@param on_update fun()? Async completion callback.
---@param opts? table Optional syntax routing options.
local function prewarm_diff_syntax(filename, diff_text, hunk_staged, callback_key, on_update, opts)
  local status_buf = session.status and session.status.buf or nil
  return trace.span("syntax.prewarm_diff_syntax", status_buf, {
    file = filename,
    callback_key = callback_key,
    diff_len = #(diff_text or ""),
    staged_count = #(hunk_staged or {}),
    syntax_source = opts and opts.syntax_source or nil,
  }, function()
    opts = opts or {}
    local syntax_diff_text = opts.syntax_diff_text or diff_text
    local use_file_syntax = trace.span("syntax.prewarm_diff_syntax.uses_file_syntax", status_buf, {
      file = filename,
      callback_key = callback_key,
      syntax_source = opts.syntax_source,
      staged_count = #(hunk_staged or {}),
    }, function()
      return diff_uses_file_syntax(hunk_staged, opts)
    end)
    local new_side_matches_file = false
    if use_file_syntax then
      new_side_matches_file = trace.span("syntax.prewarm_diff_syntax.new_side_matches_file", status_buf, {
        file = filename,
        callback_key = callback_key,
        diff_len = #(syntax_diff_text or ""),
      }, function()
        return diff_new_side_matches_file(filename, syntax_diff_text)
      end)
    end
    trace.event("syntax.prewarm_diff_syntax.route", status_buf, {
      file = filename,
      callback_key = callback_key,
      use_file_syntax = use_file_syntax,
      new_side_matches_file = new_side_matches_file,
      diff_len = #(diff_text or ""),
      syntax_diff_len = #(syntax_diff_text or ""),
    })
    if use_file_syntax and new_side_matches_file then
      local old_syntax, old_pending = trace.span("syntax.prewarm_diff_syntax.cached_old_file", status_buf, {
        file = filename,
        callback_key = callback_key,
        diff_len = #(syntax_diff_text or ""),
      }, function()
        return cached_old_file_syntax(filename, syntax_diff_text, callback_key .. ":old-file", on_update)
      end)
      if not old_syntax and not old_pending then
        trace.span("syntax.prewarm_diff_syntax.fallback_old_diff", status_buf, {
          file = filename,
          callback_key = callback_key,
          diff_len = #(diff_text or ""),
        }, function()
          cached_diff_syntax(filename, diff_text, "old", callback_key .. ":old", on_update)
        end)
      end
      local syntax, pending = trace.span("syntax.prewarm_diff_syntax.cached_file", status_buf, {
        file = filename,
        callback_key = callback_key,
      }, function()
        return cached_file_syntax(filename, callback_key .. ":file", on_update)
      end)
      if not syntax and not pending then
        trace.span("syntax.prewarm_diff_syntax.fallback_new_diff", status_buf, {
          file = filename,
          callback_key = callback_key,
          diff_len = #(diff_text or ""),
        }, function()
          cached_diff_syntax(filename, diff_text, "new", callback_key .. ":new", on_update)
        end)
      end
    else
      trace.span("syntax.prewarm_diff_syntax.diff_old", status_buf, {
        file = filename,
        callback_key = callback_key,
        diff_len = #(diff_text or ""),
      }, function()
        cached_diff_syntax(filename, diff_text, "old", callback_key .. ":old", on_update)
      end)
      trace.span("syntax.prewarm_diff_syntax.diff_new", status_buf, {
        file = filename,
        callback_key = callback_key,
        diff_len = #(diff_text or ""),
      }, function()
        cached_diff_syntax(filename, diff_text, "new", callback_key .. ":new", on_update)
      end)
    end
  end)
end

--- Combines all hunk diff texts for a file into a single composite unified diff string.
---@param file table Status file entry descriptor.
---@return string? diff_text Combined unified diff text, or nil if empty.
local function status_file_syntax_diff_text(file)
  return trace.span("syntax.status_file_syntax_diff_text", session.status and session.status.buf or nil, {
    file = file and file.filename or nil,
  }, function()
    if not file then return nil end
    local hunks = trace.span("syntax.status_file_syntax_diff_text.hunks", session.status and session.status.buf or nil, {
      file = file.filename,
    }, function()
      return status_diff_hunks_for_file(file)
    end)
    local diffs = {}
    for _, hunk in ipairs(hunks) do
      if hunk.diff and hunk.diff ~= "" then diffs[#diffs + 1] = hunk.diff end
    end
    if #diffs == 0 then return nil end
    local diff_text = table.concat(diffs, "\n")
    trace.event("syntax.status_file_syntax_diff_text.result", session.status and session.status.buf or nil, {
      file = file.filename,
      hunk_count = #hunks,
      diff_count = #diffs,
      diff_len = #diff_text,
    })
    return diff_text
  end)
end

--- Computes the maximum number of hunks to proactively prewarm for a file under the cursor.
---@param hunk_count integer Total count of hunks in the file.
---@param options? table Optional configuration options table.
---@return integer budget Maximum number of hunks to prewarm.
local function status_prewarm_hunk_budget(hunk_count, options)
  options = options or config.options or config.options or config.defaults
  hunk_count = math.max(0, math.floor(tonumber(hunk_count) or 0))
  local max_hunks = tonumber(options and options.status_cursor_prewarm_max_hunks)
  if max_hunks == nil then max_hunks = tonumber(config.defaults.status_cursor_prewarm_max_hunks) or 12 end
  -- A non-positive budget disables cursor-driven file prewarm entirely.
  if max_hunks <= 0 then return 0 end
  return math.min(hunk_count, math.floor(max_hunks))
end

--- Proactively initiates Tree-sitter parses for hunks belonging to a file within budget limits.
---@param file table Status file entry descriptor.
---@param callback_key_prefix string Prefix for callback listener keys.
---@param on_update fun()? Async completion callback.
---@param opts? table Optional syntax options.
local function prewarm_file_diff_syntax(file, callback_key_prefix, on_update, opts)
  return trace.span("syntax.prewarm_file_diff_syntax", session.status and session.status.buf or nil, {
    file = file and file.filename or nil,
    callback_key_prefix = callback_key_prefix,
    syntax_source = opts and opts.syntax_source or nil,
  }, function()
    if not (file and file.filename) then return end
    opts = opts or {}
    local combined_diff = nil
    if opts.syntax_source == "file" then
      combined_diff = trace.span("syntax.prewarm_file_diff_syntax.combined_diff", session.status and session.status.buf or nil, {
        file = file.filename,
        callback_key_prefix = callback_key_prefix,
      }, function()
        return status_file_syntax_diff_text(file)
      end)
    end
    if type(combined_diff) == "string" and combined_diff ~= "" then
      opts = vim.tbl_extend("force", opts, { syntax_diff_text = combined_diff })
    end
    local hunks = trace.span("syntax.prewarm_file_diff_syntax.hunks", session.status and session.status.buf or nil, {
      file = file.filename,
      callback_key_prefix = callback_key_prefix,
    }, function()
      return status_diff_hunks_for_file(file)
    end)
    local hunk_budget = status_prewarm_hunk_budget(#hunks)
    trace.event("syntax.prewarm_file_diff_syntax.start_hunks", session.status and session.status.buf or nil, {
      file = file.filename,
      callback_key_prefix = callback_key_prefix,
      hunk_count = #hunks,
      prewarm_budget = hunk_budget,
      capped = hunk_budget < #hunks,
      combined_diff_len = type(combined_diff) == "string" and #combined_diff or nil,
    })
    -- Bound cursor-driven prewarm: hovering a many-hunk file must not fan out into
    -- hundreds of Tree-sitter parses, which froze the editor on large diffs.
    local warmed = 0
    for hunk_index, hunk in ipairs(hunks) do
      if warmed >= hunk_budget then break end
      if hunk.diff and hunk.diff ~= "" then
        local callback_key = ("%s:%s:%d"):format(callback_key_prefix, file.filename, hunk_index)
        M.prewarm_diff_syntax(file.filename, hunk.diff, { hunk.staged }, callback_key, on_update, opts)
        warmed = warmed + 1
      end
    end
  end)
end

--- Resolves the preferred syntax source (`"file"` or `"diff"`) for a status view entry kind.
---@param entry_kind string? Status view entry kind string.
---@return "file"|"diff" source Preferred syntax source.
local function status_syntax_source_for_entry_kind(entry_kind)
  if entry_kind == nil
    or entry_kind == "file"
    or entry_kind == "hunk"
    or entry_kind == "pr_file"
    or entry_kind == "pr_hunk" then
    return "file"
  end
  return "diff"
end

-- Public surface (init/hunk_model/render reach these via seams).
M.file_source_lines = file_source_lines
M.old_file_syntax_source_lines = old_file_syntax_source_lines
M.diff_new_side_matches_file = diff_new_side_matches_file
M.cached_old_file_syntax = cached_old_file_syntax
M.diff_uses_file_syntax = diff_uses_file_syntax
M.prewarm_diff_syntax = prewarm_diff_syntax
M.status_file_syntax_diff_text = status_file_syntax_diff_text
M.status_prewarm_hunk_budget = status_prewarm_hunk_budget
M.status_syntax_source_for_entry_kind = status_syntax_source_for_entry_kind
M.treesitter_source_buffer = treesitter_source_buffer
M.clear_treesitter_source_buffers = clear_treesitter_source_buffers
M.mark_syntax_scratch_buffer = mark_syntax_scratch_buffer
M.syntax_buffer_filetype = syntax_buffer_filetype
M.treesitter_line_segments = treesitter_line_segments
M.cached_file_syntax = cached_file_syntax
M.diff_syntax_source_lines = diff_syntax_source_lines
M.cached_diff_syntax = cached_diff_syntax
M.prewarm_file_diff_syntax = prewarm_file_diff_syntax

return M
