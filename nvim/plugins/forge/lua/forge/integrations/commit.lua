local control_keys = require("forge.shared.keymaps").controls
--- Commit flow for Forge, modelled on Neogit.
---
--- Forge's commit action runs `git commit` as a job with a headless "fake editor" wired to
--- GIT_EDITOR, and reuses the diff-preview window above the Trouble pane:
---   1. Git runs the pre-commit hook first; its output streams into that window
---      (a console buffer).
---   2. When git invokes the editor, the headless instance RPCs back to *this*
---      (parent) nvim, which swaps the same window's buffer to the commit
---      message buffer. `<C-c><C-c>` writes it and lets the headless editor exit
---      0 (git commits); `<C-q>` exits non-zero (git aborts).
---   3. On success/abort the window is handed back to the preview (and the list
---      refreshes). On a real failure the window shows a buffer with git's error
---      output until dismissed with `q`.
---
--- The bridge is the same one Neogit uses: git's editor step can't be driven
--- from the running instance, so a child nvim relays it over RPC (`sockconnect`
--- + `rpcrequest`/`rpcnotify` over the `$NVIM` pipe).

local M = {}

local session = require("forge.session")
local git_write = require("forge.git.write")
local perf = require("forge.infra.perf")

---Keep the subject in normal text and style file headings like Forge Status.
---@param buf integer
function M.setup_message(buf)
  vim.bo[buf].filetype = "gitcommit"
  if vim.b[buf].current_syntax == "gitcommit" then
    vim.api.nvim_buf_call(buf, function()
      vim.cmd("syntax clear gitcommitSummary gitcommitHeader")
      vim.cmd([[syntax match ForgeStatusHeader /\%(^# \)\@<=Changes .*:$/ contained containedin=gitcommitComment,gitcommitSelected,gitcommitDiscarded]])
    end)
  end
end

---@class ForgeCommitTrace
---@field started integer
---@field id string
---@field operation string
---@field editor_opened? integer
---@field submitted? integer

---@param trace ForgeCommitTrace
---@param event string
---@param fields? table
local function record(trace, event, fields)
  local payload = vim.tbl_extend("force", {
    request_id = trace.id, operation = trace.operation, elapsed_ms = perf.elapsed_ms(trace.started),
  }, fields or {})
  perf.event("diff", "commit." .. event, payload)
end

-- Active commit session.
-- { win, list_win, prev_buf, prev_winbar, console, on_done, aborted }
M._active = nil

-- Root resolution precedes the active session record. Reserve admission across
-- that interval so repeated commit actions cannot launch concurrent Git writers.
M._admission_pending = false

-- ─── fake editor command ────────────────────────────────────────────────────

--- Config root holding this module, so the `--clean` headless editor can
--- `require` it (it has no user runtimepath otherwise). The source path is relative when
--- the runtimepath entry is, and Git starts the editor in the repository, so resolve it
--- to an absolute path at load time, while the working directory still matches it.
local module_source = vim.fn.fnamemodify(debug.getinfo(1, "S").source:sub(2), ":p"):gsub("\\", "/")
local function runtimepath_root()
  -- Strip /lua/forge/... to the config root holding lua/, depth-agnostic so the
  -- module can move within the plugin without breaking the headless editor's require path.
  return (module_source:gsub("/lua/forge/.*$", ""))
end

--- The GIT_EDITOR command: a headless nvim that runs M.client(). Mirrors
--- Neogit's construction (shellescape per token) so git's shell can parse it.
local function remote_editor_cmd(parent)
  local nvim = vim.fn.shellescape(vim.v.progpath)
  local rtp_cmd = vim.fn.shellescape(("set runtimepath^=%s"):format(vim.fn.fnameescape(runtimepath_root())))
  local lua_cmd = vim.fn.shellescape(("lua require('forge.integrations.commit').client(%q)"):format(parent))
  return table.concat({
    nvim, "--headless", "--clean", "--noplugin", "-n", "-R",
    "-c", rtp_cmd, "-c", lua_cmd,
  }, " ")
end

-- ─── headless client: bridges git's editor step back to the parent ──────────

--- Runs inside the headless GIT_EDITOR instance. Asks the parent nvim to open
--- the message buffer, then keeps running (event loop) until the parent sends
--- `qall` (commit) or `cq` (abort). On any failure, exits non-zero so git
--- aborts instead of hanging on a child that never opened a buffer.
---@param parent string Parent editor server address.
function M.client(parent)
  local ok, err = pcall(function()
    local target = vim.fn.argv()[1]
    assert(target and target ~= "", "no editor target")
    target = vim.fn.fnamemodify(target, ":p")

    assert(parent and parent ~= "", "missing parent server")

    local client_addr = vim.fn.serverstart()
    -- Git passes this worktree's COMMIT_EDITMSG after prepare-commit-msg has run.
    local marker, failure, reason = vim.uv.fs_stat(vim.fs.joinpath(vim.fs.dirname(target), "MERGE_HEAD"))
    assert(marker or reason == "ENOENT", failure)
    local code = ("lua require('forge.integrations.commit').editor(%q, %q, %s)"):format(target, client_addr, tostring(marker ~= nil))
    local connected, chan = pcall(vim.fn.sockconnect, "pipe", parent, { rpc = true })
    assert(connected and chan ~= 0, "cannot reach parent nvim at " .. tostring(parent))
    vim.rpcrequest(chan, "nvim_command", code)
    local parent_watch = vim.uv.new_timer()
    assert(parent_watch, "cannot monitor parent nvim")
    parent_watch:start(1000, 1000, vim.schedule_wrap(function()
      if vim.api.nvim_get_chan_info(chan).id == chan then return end
      parent_watch:stop()
      parent_watch:close()
      vim.cmd("cq")
    end))
  end)
  if not ok then
    pcall(vim.api.nvim_echo, { { "forge.commit (client): " .. tostring(err), "ErrorMsg" } }, true, { err = true })
    vim.cmd("cq")
  end
end

-- ─── helpers ────────────────────────────────────────────────────────────────

local function winbar(win, text)
  if win and vim.api.nvim_win_is_valid(win) then
    pcall(function() vim.wo[win].winbar = text end)
  end
end

--- Append job output (array of lines, possibly with a trailing partial) to the
--- console buffer and keep its window scrolled to the bottom.
---@param buf integer
---@param data string[]
local function append(buf, data)
  if not vim.api.nvim_buf_is_valid(buf) then return end
  local lines = {}
  for _, line in ipairs(data) do
    lines[#lines + 1] = (line:gsub("\r$", ""))
  end
  if #lines > 1 and lines[#lines] == "" then
    lines[#lines] = nil
  end
  if #lines == 0 then return end
  vim.bo[buf].modifiable = true
  local count = vim.api.nvim_buf_line_count(buf)
  local empty = count == 1 and (vim.api.nvim_buf_get_lines(buf, 0, 1, false)[1] or "") == ""
  vim.api.nvim_buf_set_lines(buf, empty and 0 or count, empty and 1 or count, false, lines)
  vim.bo[buf].modifiable = false
  for _, win in ipairs(vim.fn.win_findbuf(buf)) do
    pcall(vim.api.nvim_win_set_cursor, win, { vim.api.nvim_buf_line_count(buf), 0 })
  end
end

---@param buf integer
---@param data string?
local function append_text(buf, data)
  if not data or data == "" then return end
  append(buf, vim.split(data, "\n", { plain = true }))
end

-- ─── message editor (runs in the parent) ────────────────────────────────────

--- Swap the commit message buffer into the borrowed window and bind
--- submit/abort. Invoked over RPC from the headless client; `client_addr` is
--- the headless server to signal.
---@param target string COMMIT_EDITMSG path
---@param client_addr string headless client's server address
---@param merging boolean Whether the Git editor client observed MERGE_HEAD.
function M.editor(target, client_addr, merging)
  local st = M._active
  local editor_started = perf.now()
  if st then record(st.trace, "editor.requested") end
  local function signal(abort)
    local ok, chan = pcall(vim.fn.sockconnect, "pipe", client_addr, { rpc = true })
    if ok and chan ~= 0 then
      local sent, failure = pcall(vim.rpcnotify, chan, "nvim_command", abort and "cq" or "qall")
      if st then record(st.trace, "editor.signal", { status = sent and "sent" or "failed", cancelled = abort }) end
      if not sent then
        pcall(vim.fn.chanclose, chan)
        vim.notify("Failed to signal commit editor: " .. tostring(failure), vim.log.levels.ERROR)
      end
    elseif st then
      record(st.trace, "editor.signal", { status = "connection_failed", cancelled = abort })
    end
  end

  if not (st and st.win and vim.api.nvim_win_is_valid(st.win)) then
    signal(true) -- no window to host the editor; abort rather than hang git
    return
  end

  local buf = vim.fn.bufadd(target)
  vim.b[buf].forge_commit_buffer = true
  vim.b[buf].ai_commit_generated = not (st.amend or merging)
  vim.fn.bufload(buf)
  vim.bo[buf].buftype = ""
  vim.bo[buf].swapfile = false
  M.setup_message(buf)
  vim.bo[buf].bufhidden = "wipe"
  vim.bo[buf].modifiable = true

  vim.api.nvim_win_set_buf(st.win, buf)

  local finished = false
  local leave_autocmd
  local function finish(abort)
    require("forge.text").invalidate(buf)
    if finished then return end
    finished = true
    record(st.trace, "editor.submit", {
      cancelled = abort, ms = st.trace.editor_opened and perf.elapsed_ms(st.trace.editor_opened),
    })
    if vim.api.nvim_buf_is_valid(buf) then require("forge.integrations.ai_commit").cancel_buffer_generation(buf) end
    if M._active then M._active.aborted = abort end
    if abort and vim.api.nvim_buf_is_valid(buf) then vim.bo[buf].modified = false end
    if not abort and vim.api.nvim_buf_is_valid(buf) then
      local write_started = perf.now()
      local ok, err = pcall(vim.api.nvim_buf_call, buf, function() vim.cmd("silent write") end)
      record(st.trace, "editor.write", { ms = perf.elapsed_ms(write_started), status = ok and "ok" or "failed" })
      if not ok then
        finished = false
        vim.notify("Failed to write commit message: " .. tostring(err), vim.log.levels.ERROR, { title = "Forge commit" })
        return
      end
    end
    if leave_autocmd then pcall(vim.api.nvim_del_autocmd, leave_autocmd) end
    vim.cmd("stopinsert")
    if not abort and st.console and vim.api.nvim_buf_is_valid(st.console) and vim.api.nvim_win_is_valid(st.win) then
      vim.api.nvim_win_set_buf(st.win, st.console)
      append(st.console, { "Finalizing commit..." })
      winbar(st.win, " Committing... ")
    end
    st.trace.submitted = perf.now()
    signal(abort)
    -- Git still owns the process lifetime; M._finish hands the window back to
    -- the preview when hooks/commit finalization finish.
  end
  leave_autocmd = vim.api.nvim_create_autocmd("VimLeavePre", { once = true, callback = function() finish(true) end })

  local hints = require("forge.shared.keymap_setup").bind_commit(buf, st.amend and "amend" or "commit",
    function() finish(false) end, function() finish(true) end, function()
    if finished then return end
    require("forge.integrations.ai_commit").populate_commit_buffer_when_ready(buf, st.root or vim.fn.getcwd(), true, st.amend and "latest_commit" or nil)
  end)
  winbar(st.win, hints)
  vim.api.nvim_create_autocmd("BufWipeout", { buffer = buf, once = true, callback = function() finish(true) end })

  vim.api.nvim_set_current_win(st.win)
  -- Enter in normal mode (no startinsert): keeps <C-q>/<C-c><C-c> reliable.
  pcall(vim.api.nvim_win_set_cursor, st.win, { 1, 0 })
  st.trace.editor_opened = perf.now()
  record(st.trace, "editor.opened", { ms = perf.elapsed_ms(editor_started) })
  if not st.amend and not merging then
    require("forge.integrations.ai_commit").populate_commit_buffer_when_ready(buf, st.root or vim.fn.getcwd())
  end
end

-- ─── running git commit + result ────────────────────────────────────────────

--- Hand the borrowed window back to the Forge preview and refresh.
local function restore_preview(st)
  local started = perf.now()
  if st.prev_buf and vim.api.nvim_buf_is_valid(st.prev_buf)
      and st.win and vim.api.nvim_win_is_valid(st.win) then
    pcall(vim.api.nvim_win_set_buf, st.win, st.prev_buf)
  end
  record(st.trace, "preview.restored", { ms = perf.elapsed_ms(started) })
  if st.on_done then
    local refresh_started = perf.now()
    record(st.trace, "refresh.dispatch")
    local ok = pcall(st.on_done)
    record(st.trace, "refresh.dispatched", { ms = perf.elapsed_ms(refresh_started), status = ok and "ok" or "failed" })
  end
end

--- Report the result of the commit: success/abort hand the window back to the
--- preview; a real failure shows git's output in the window until `q`.
function M._finish(code)
  local st = M._active
  if not st then return end
  record(st.trace, "finished", {
    code = code, cancelled = st.aborted,
    ms = st.trace.submitted and perf.elapsed_ms(st.trace.submitted),
  })
  M._active = nil

  local output = (st.console and vim.api.nvim_buf_is_valid(st.console))
      and vim.api.nvim_buf_get_lines(st.console, 0, -1, false) or {}

  session.suspend_preview = false
  winbar(st.win, st.prev_winbar or "")

  if code == 0 or st.aborted then
    if code == 0 then
      local cleanup_started = perf.now()
      if st.on_success then pcall(st.on_success) end
      local ai_commit = require("forge.integrations.ai_commit")
      if ai_commit.state(st.root, "HEAD") then ai_commit.clear(st.root) end
      record(st.trace, "cleanup", { ms = perf.elapsed_ms(cleanup_started) })
    end
    vim.notify(code == 0 and (st.amend and "Amend complete" or "Commit complete") or "Commit aborted", vim.log.levels.INFO)
    -- Restore the borrowed window before wiping its console, which can close the tab.
    restore_preview(st)
    if st.console and vim.api.nvim_buf_is_valid(st.console) then
      pcall(vim.api.nvim_buf_delete, st.console, { force = true })
    end
    return
  end

  -- Real failure: show git's output in the window; q hands it back.
  local errbuf = st.console
  if not (errbuf and vim.api.nvim_buf_is_valid(errbuf)) then
    errbuf = vim.api.nvim_create_buf(false, true)
    vim.bo[errbuf].bufhidden = "wipe"
    vim.bo[errbuf].filetype = "git"
    vim.api.nvim_buf_set_lines(errbuf, 0, -1, false, output)
  end
  append(errbuf, { "", ("✗ git commit exited %d   (q to dismiss)"):format(code) })
  if st.win and vim.api.nvim_win_is_valid(st.win) then
    pcall(vim.api.nvim_win_set_buf, st.win, errbuf)
    winbar(st.win, " %#ErrorMsg# Commit failed %* — %#Comment#q%* dismiss ")
    pcall(vim.api.nvim_set_current_win, st.win)
  end
  for _, key in ipairs(control_keys.dismiss) do
    vim.keymap.set("n", key, function()
      winbar(st.win, st.prev_winbar or "")
      restore_preview(st)
      if vim.api.nvim_buf_is_valid(errbuf) then pcall(vim.api.nvim_buf_delete, errbuf, { force = true }) end
    end, { buffer = errbuf, nowait = true, silent = true })
  end
end

--- Run Git's commit editor in `opts.win` and restore the preview when Git exits.
--- `amend` edits the latest message while preserving staged changes.
---@param opts { win: number, workspace?: string, list_win?: number, amend?: boolean, on_done?: function, on_success?: function }
function M.commit(opts)
  opts = opts or {}
  local win = opts.win
  if not (win and vim.api.nvim_win_is_valid(win)) then
    vim.notify("No diff window to host the commit", vim.log.levels.ERROR)
    return
  end
  if M._admission_pending or M._active then
    vim.notify("A commit is already in progress", vim.log.levels.WARN, { title = "Forge commit" })
    return
  end
  M._admission_pending = true
  local started = perf.now()
  local trace = { started = started, id = ("commit:%s:%s"):format(vim.fn.getpid(), started),
    operation = opts.amend and "amend" or "commit" }
  record(trace, "started")

  local function resolve_root(command, system_options, callback)
    if opts.workspace then
      vim.schedule(function() callback({ code = 0, stdout = opts.workspace }) end)
      return
    end
    return vim.system(command, system_options, callback)
  end
  local ok, root_process_or_error = pcall(resolve_root, { "git", "rev-parse", "--show-toplevel" }, {
    text = true,
    stdout = true,
    stderr = true,
  }, function(result)
    vim.schedule(function()
      record(trace, "root.resolved", { ms = perf.elapsed_ms(started), code = result.code })
      local root = vim.trim(result.stdout or "")
      if result.code ~= 0 or root == "" then
        M._admission_pending = false
        local message = vim.trim(result.stderr or "")
        vim.notify(message ~= "" and message or "Not a git repository", vim.log.levels.ERROR)
        return
      end
        if not vim.api.nvim_win_is_valid(win) then
          M._admission_pending = false
          vim.notify("No diff window to host the commit", vim.log.levels.ERROR)
          return
        end

        local console = vim.api.nvim_create_buf(false, true)
        vim.bo[console].bufhidden = "hide"
        vim.bo[console].filetype = "git"

        M._active = {
          trace = trace,
          win = win,
          list_win = opts.list_win,
          prev_buf = vim.api.nvim_win_get_buf(win),
          prev_winbar = vim.wo[win].winbar,
          console = console,
          on_done = opts.on_done,
          on_success = opts.on_success,
          aborted = false,
          root = root,
          amend = opts.amend == true,
        }
        M._admission_pending = false

        session.suspend_preview = true
        vim.api.nvim_win_set_buf(win, console)
        vim.wo[win].number = false
        vim.wo[win].relativenumber = false
        vim.wo[win].wrap = true
        winbar(win, opts.amend and " Amending... " or " Committing... ")

        local server = vim.v.servername
        if server == nil or server == "" then server = vim.fn.serverstart() end

        local editor = remote_editor_cmd(server)
        record(trace, "write.dispatch")
        local commit_ok, commit_process_or_error = pcall(git_write.execute, root, {
          kind = "commit_editor", command = editor, amend = opts.amend == true,
        }, function(commit_result)
          if not commit_result.ok and commit_result.output ~= "" then
            append_text(console, commit_result.output)
          end
          M._finish(commit_result.code)
        end, function(data)
          append_text(console, data)
        end, trace.id)

        if not commit_ok then
          record(trace, "write.start_failed")
          local message = "Failed to start `git commit`: " .. tostring(commit_process_or_error)
          append(console, { message })
          vim.notify(message, vim.log.levels.ERROR, { title = "Diff Review" })
          M._finish(1)
        end
    end)
  end)
  if not ok then
    record(trace, "root.failed")
    M._admission_pending = false
    vim.notify(
      "Failed to start `git rev-parse`: " .. tostring(root_process_or_error),
      vim.log.levels.ERROR,
      { title = "Diff Review" }
    )
  end
end

return M
