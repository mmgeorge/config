local M = {}

---@class ForgeJsonlLog
---@field append fun(record: table): boolean Whether the queue admitted the record.
---@field idle fun(): boolean

---@param directory string
---@param complete fun(failure?: string)
local function ensure_directory(directory, complete)
  vim.uv.fs_mkdir(directory, 448, function(failure)
    if not failure or failure:match("^EEXIST:") then complete() return end
    local parent = vim.fs.dirname(directory)
    if not failure:match("^ENOENT:") or not parent or parent == directory then complete(failure) return end
    ensure_directory(parent, function(parent_failure)
      if parent_failure then complete(parent_failure) return end
      vim.uv.fs_mkdir(directory, 448, function(create_failure)
        if create_failure and create_failure:match("^EEXIST:") then complete()
        else complete(create_failure) end
      end)
    end)
  end)
end

---@class ForgeJsonlLogOptions
---@field rotation_bytes? integer Defaults to 2 MiB.
---@field segments? integer Previous segments kept as .1, .2, and so on. Defaults to 1.
---@field queue_records? integer Unwritten record limit. Unbounded by default.
---@field queue_bytes? integer Unwritten byte limit. Unbounded by default.

---@param target string
---@param segments integer
---@param complete fun(failure?: string)
local function shift_segments(target, segments, complete)
  if segments == 0 then complete() return end
  local source = segments == 1 and target or target .. "." .. (segments - 1)
  vim.uv.fs_rename(source, target .. "." .. segments, function(failure)
    if failure and not failure:match("^ENOENT:") then complete(failure) return end
    shift_segments(target, segments - 1, complete)
  end)
end

--- Creates one ordered asynchronous writer for a process-owned JSONL path.
--- Rotation applies between batches and never splits or truncates an individual record.
---@param path fun(): string
---@param report fun(failure: string)
---@param options? ForgeJsonlLogOptions
---@return ForgeJsonlLog
function M.new(path, report, options)
  options = options or {}
  local rotation_bytes = options.rotation_bytes or 2 * 1024 * 1024
  local queue_records, queue_bytes = options.queue_records or math.huge, options.queue_bytes or math.huge
  local pending, pending_bytes = {}, 0
  local writing, scheduled, resume = false, false, false
  local directory_ready
  local flush
  local function schedule()
    if writing or scheduled or #pending == 0 then return end
    scheduled = true
    vim.schedule(function() scheduled = false flush() end)
  end
  flush = function()
    if writing or #pending == 0 then return end
    writing = true
    local target = path()
    local contents = table.concat(pending)
    pending, pending_bytes = {}, 0
    local offset = 0
    local function fail(failure)
      if offset < #contents then
        table.insert(pending, 1, contents:sub(offset + 1))
        pending_bytes = pending_bytes + #contents - offset
      end
      resume = resume or offset > 0
      writing = false
      report(tostring(failure))
    end
    local function open()
      vim.uv.fs_open(target, "a", 384, function(failure, descriptor)
        if failure or not descriptor then fail(failure or "Log file did not open") return end
        local function write_next()
          vim.uv.fs_write(descriptor, contents:sub(offset + 1), -1, function(write_failure, count)
            if write_failure or not count or count == 0 then
              vim.uv.fs_close(descriptor, function() fail(write_failure or "Log write made no progress") end)
              return
            end
            offset = offset + count
            if offset < #contents then write_next() return end
            vim.uv.fs_close(descriptor, function(close_failure)
              writing, resume = false, false
              if close_failure then report(tostring(close_failure)) end
              schedule()
            end)
          end)
        end
        write_next()
      end)
    end
    local function rotate()
      if resume then open() return end
      vim.uv.fs_stat(target, function(failure, stat)
        if failure and not failure:match("^ENOENT:") then fail(failure) return end
        if not stat or stat.size < rotation_bytes then open() return end
        shift_segments(target, options.segments or 1, function(rename_failure)
          if rename_failure then fail(rename_failure) return end
          open()
        end)
      end)
    end
    local directory = vim.fs.dirname(target)
    if directory_ready == directory then rotate() return end
    ensure_directory(directory, function(failure)
      if failure then fail(failure) return end
      directory_ready = directory
      rotate()
    end)
  end
  return {
    append = function(record)
      local success, encoded = pcall(vim.json.encode, record)
      if not success then report(tostring(encoded)) return false end
      local line = encoded .. "\n"
      local admitted = #pending < queue_records and pending_bytes + #line <= queue_bytes
      if admitted then
        pending[#pending + 1] = line
        pending_bytes = pending_bytes + #line
      end
      -- A failed write keeps its records, so a full queue must still retry to drain.
      schedule()
      return admitted
    end,
    idle = function() return not writing and not scheduled and #pending == 0 end,
  }
end

return M
