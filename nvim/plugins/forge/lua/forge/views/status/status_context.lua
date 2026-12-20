local control_keys = require("forge.shared.command_specs").controls
local rpc = require("forge.rpc")
local M = {}
local ai_commit = require("forge.integrations.ai_commit")
local gh = require("forge.integrations.gh")
local notifications = require("forge.infra.notifications")

local pr_cache = {}
local pr_cache_order = {}

---Look up a title from a branch PR already retained by Status.
---@param hostname string
---@param repo string
---@param number integer
---@return string?
function M.cached_pr_title(hostname, repo, number)
  local url = ("https://%s/%s/pull/%d"):format(hostname, repo, number):lower()
  for _, entry in pairs(pr_cache) do
    local pr = entry.pr
    if pr and type(pr.url) == "string" and pr.url:lower() == url then return pr.title end
  end
end

local function cache_key(workspace, info)
  return vim.json.encode({ require("github.repo_cache").hostname(), vim.fs.normalize(workspace),
    type(info.branch) == "string" and info.branch or "",
    (not info.branch or info.branch == "") and info.head or "" })
end

local function retain_pr(key, pr, presentation)
  if not pr_cache[key] then
    pr_cache_order[#pr_cache_order + 1] = key
    if #pr_cache_order > 32 then pr_cache[table.remove(pr_cache_order, 1)] = nil end
  end
  pr_cache[key] = { pr = vim.deepcopy(pr), presentation = vim.deepcopy(presentation) }
end

local function confirm_create_pull_request(callback)
  require("forge.infra.confirm").open({ "No GitHub PR found for this branch.", "", "Create a draft PR now?" },
    callback, nil, { title = "ForgeStatus", min_width = 40 })
end

---@param prs ForgeGhPR[]? Array of pull request descriptors.
---@return ForgeGhPR? active Newest active pull request.
---@return ForgeGhPR? closed Newest closed pull request fallback.
local function select_branch_pr(prs)
  local ordered = vim.deepcopy(prs or {})
  table.sort(ordered, function(left, right)
    return tonumber(left.number) > tonumber(right.number)
  end)
  local active
  local closed
  for _, pr in ipairs(ordered) do
    local state = tostring(pr.state or "OPEN"):upper()
    if not active and state == "OPEN" then active = pr end
    if not closed and state == "CLOSED" then closed = pr end
  end
  return active, closed
end

---Publish the cached PR immediately, then refresh it while the view is alive.
---@param workspace string
---@param info {branch?:string, head?:string|table}
---@param alive fun():boolean
---@param receive fun(pr:ForgeGhPR?, presentation:{state:string,text:string}, result?:ForgeGhPRResult)
---@return fun()? cancel Stop a delayed lookup when its owner closes.
function M.lookup_pr(workspace, info, alive, receive)
  local key = cache_key(workspace, info)
  local cached = pr_cache[key]
  local pr = cached and vim.deepcopy(cached.pr) or nil
  local presentation = cached and vim.deepcopy(cached.presentation) or { state = "fetching", text = "" }
  receive(pr, presentation)
  local function accept_pr(result, state)
    if not alive() then return end
    if result.ok then
      pr = result.pr
      presentation = { state = state or (pr and "ready" or "none"), text = pr and pr.title or "" }
      retain_pr(key, pr, presentation)
    elseif not cached then
      presentation = { state = result.unavailable and "unavailable" or "error", text = "" }
    end
    receive(pr, presentation, result)
  end
  local config = require("forge.infra.config")
  local settings = config.options or config.defaults
  if settings.pr_lookup_mode == "mock-delay" then
    local timer = vim.defer_fn(function()
      accept_pr({ ok = true })
    end, math.max(1, tonumber(settings.pr_mock_delay_ms) or 5000))
    return function()
      if not timer:is_closing() then timer:stop() timer:close() end
    end
  elseif type(info.branch) == "string" and info.branch ~= "" then
    gh.prs_for_branch_async(workspace, info.branch, nil, function(result)
      if not alive() then return end
      if not result.ok or result.unavailable then accept_pr(result) return end
      local active, closed = select_branch_pr(result.prs)
      local candidate = active or closed
      if not candidate then accept_pr({ ok = true }) return end
      gh.pr_async(workspace, candidate.number, candidate.repo, function(detail)
        accept_pr(detail, detail.ok and (active and "ready" or "closed") or nil)
      end)
    end)
  else
    gh.current_pr_async(workspace, accept_pr)
  end
end

function M.producer_handlers(options)
  ---@type table|false
  local remote_active = false
  local function refresh()
    if options.is_alive() then options.refresh_status() end
  end
  local function window()
    return type(options.window) == "function" and options.window() or options.window
  end
  local function open_pull_request(review)
    if not options.is_alive() then return end
    local context = options.context and options.context()
    if not context then notifications.error("Pull request context is still loading") return end
    context.open_pull_request(window(), review)
  end
  local function write(action)
    if not options.is_alive() then return end
    local console = vim.api.nvim_create_buf(false, true)
    vim.bo[console].bufhidden = "wipe"
    vim.bo[console].filetype = "git"
    local rows = 0
    local function progress(text)
      if not vim.api.nvim_buf_is_valid(console) then return end
      local lines = vim.split(text, "\n", { plain = true, trimempty = true })
      if #lines == 0 then return end
      vim.bo[console].modifiable = true
      vim.api.nvim_buf_set_lines(console, rows, -1, false, lines)
      rows = rows + #lines
      vim.bo[console].modifiable = false
    end
    local host_window = window()
    local previous = host_window and vim.api.nvim_win_is_valid(host_window) and vim.api.nvim_win_get_buf(host_window)
    if previous then vim.api.nvim_win_set_buf(host_window, console) end
    require("forge.git.write").execute(options.workspace, action, function(result)
      if result.ok then
        if previous and vim.api.nvim_win_is_valid(host_window) and vim.api.nvim_win_get_buf(host_window) == console
            and vim.api.nvim_buf_is_valid(previous) then vim.api.nvim_win_set_buf(host_window, previous) end
        if vim.api.nvim_buf_is_valid(console) then vim.api.nvim_buf_delete(console, { force = true }) end
      else
        progress(result.output)
        notifications.error("Git " .. action.kind .. " failed: " .. result.output)
        if vim.api.nvim_buf_is_valid(console) then
          vim.keymap.set("n", control_keys.close, function()
            if previous and vim.api.nvim_win_is_valid(host_window) and vim.api.nvim_buf_is_valid(previous) then
              vim.api.nvim_win_set_buf(host_window, previous)
            end
            if vim.api.nvim_buf_is_valid(console) then vim.api.nvim_buf_delete(console, { force = true }) end
          end, { buffer = console, nowait = true, silent = true })
        end
      end
      refresh()
    end, progress)
  end
  local function remote(action)
    if not options.is_alive() or remote_active then return end
    local context = options.context and options.context()
    if not context then notifications.error("Repository context is still loading") return end
    local spinner = require("forge.render.spinner")
    local operation = { status = action == "push" and "Pushing…" or "Pulling…" }
    remote_active = operation
    local function publish(frame)
      context.set_remote_action({ action = action, status = frame .. " " .. operation.status }, frame)
    end
    local stop_spinner = spinner.watch(function()
      return remote_active == operation and options.is_alive()
    end, publish)
    require("forge.git.write").execute(options.workspace, { kind = action }, function(result)
      if remote_active ~= operation then return end
      stop_spinner()
      remote_active = false
      context.set_remote_action(nil)
      if not result.ok then notifications.error("Git " .. action .. " failed: " .. result.output) end
      refresh()
    end, function(text)
      if remote_active ~= operation or not options.is_alive() then return end
      local latest, percentage
      for line in text:gmatch("[^\r\n]+") do
        line = vim.trim(line)
        if line ~= "" and not line:match("^Total %d+ %(delta ") then latest = line end
        if line:match(":%s*%d+%%") then percentage = line end
      end
      latest = percentage or latest
      if latest then
        operation.status = latest
        context.set_remote_action({ action = action, status = spinner.frame_at(vim.uv.now()) .. " " .. latest })
      end
    end)
  end
  local function worktree(action)
    if not options.is_alive() then return end
    local info = type(options.context_info) == "function" and options.context_info() or options.context_info
    if not info then notifications.error("Repository context is still loading") return end
    require("forge.views.status.worktree").pick(action, info, window(), options.is_alive)
  end
  local function start_commit(amend)
    if not options.is_alive() then return end
    if not amend then
      local info = type(options.context_info) == "function" and options.context_info() or options.context_info
      local merge = type(info) == "table" and type(info.merge) == "table" and info.merge or nil
      require("forge.views.status.commit_draft").open(window(), options.workspace, merge,
        options.status_files(), options.submit_commit)
      return
    end
    require("forge.integrations.commit").commit({ win = window(), workspace = options.workspace,
      amend = amend, on_done = refresh, on_success = function()
        local context = options.context and options.context()
        if context then context.clear_about() end
      end })
  end
  return {
    commit = function() start_commit(false) end,
    commit_amend = function() start_commit(true) end,
    regenerate_about = function()
      if not options.is_alive() then return end
      local context = options.context and options.context()
      if not context then notifications.error("Repository context is still loading") return end
      context.generate_about(true)
    end,
    push = function() remote("push") end,
    pull = function() remote("pull") end,
    pr = function() open_pull_request(false) end,
    review = function() open_pull_request(true) end,
    worktree_new = function() worktree("new") end,
    worktree_branch = function() worktree("branch") end,
    worktree_open = function() worktree("open") end,
    branch_create = function()
      if not options.is_alive() then return end
      local info = type(options.context_info) == "function" and options.context_info() or options.context_info
      if not info then notifications.error("Repository context is still loading") return end
      local prefix = info.branch_prefix or ""
      require("forge.views.status.dialogs").branch_name(prefix, function(name)
        if not name or not options.is_alive() then return end
        name = vim.trim(name)
        if name ~= "" and name ~= prefix then write({ kind = "create_branch", name = name }) end
      end)
    end,
  }
end

function M.attach(options)
  local context_request = options.request or function(params, callback)
    rpc.repository_status_context(params, callback)
  end
  assert(type(options.document_id) == "string" and type(options.workspace) == "string", "missing Status context identity")
  assert(type(options.present) == "function" and type(options.is_alive) == "function", "missing Status context owner")
  assert(type(options.capture_input) == "function" and type(options.is_input_current) == "function", "missing Status input owner")
  assert(type(options.get_about_source) == "function", "missing Status About source")
  local owner = { closed = false, revision = 0,
    presentation = { pr = { state = "fetching", text = "" }, about = { state = "none", text = "" } } }
  local function alive(revision)
    return not owner.closed and options.is_alive() and (revision == nil or revision == owner.revision)
  end
  local function cancel_lookup()
    if owner.cancel_pr then
      owner.cancel_pr()
      owner.cancel_pr = nil
    end
  end
  local function publish()
    if alive() then options.present(vim.deepcopy(owner.presentation)) end
  end

  local function adopt_merge(merge)
    if vim.deep_equal(merge, owner.merge) then return false end
    owner.merge = merge
    owner.about_revision = (owner.about_revision or 0) + 1
    if owner.stop_about_request then owner.stop_about_request() owner.stop_about_request = nil end
    if owner.stop_about_progress then owner.stop_about_progress() owner.stop_about_progress = nil end
    owner.about_source = nil
    owner.about_started = merge ~= nil
    local subject = merge and (merge.subject or "Merge in progress")
    owner.about = subject and { state = "ready", message = subject } or nil
    owner.presentation.about = { state = subject and "ready" or "none", text = subject or "", merge = merge }
    return true
  end

  ---@param action? {action: "push"|"pull", status: string}
  ---@param frame? string
  function owner.set_remote_action(action, frame)
    if not alive() then return end
    local previous = owner.presentation.remote_action
    owner.presentation.remote_action = action
    if frame and previous and action and action.action == previous.action and options.animate then
      options.animate(action.action == "push" and "push" or "upstream", frame)
      return
    end
    publish()
  end

  function owner.generate_about(force)
    if not alive() then return end
    if owner.merge and not force then return end
    if owner.stop_about_progress then owner.stop_about_progress() owner.stop_about_progress = nil end
    owner.about_started = true
    owner.about_source = options.get_about_source()
    owner.about_revision = (owner.about_revision or 0) + 1
    local revision = owner.about_revision
    local function accept_about(result)
      if not alive() or revision ~= owner.about_revision then return end
      if owner.stop_about_progress then owner.stop_about_progress() owner.stop_about_progress = nil end
      owner.about = result
      local function present_about(progress_text, frame)
        local previous = owner.presentation.about
        owner.presentation.about = { state = result.state, text = progress_text or result.message or "", model = result.model,
          merge = owner.merge }
        if frame and previous.state == "generating" and previous.model == result.model and options.animate then
          options.animate("about", frame)
          return
        end
        publish()
      end
      if result.state == "generating" then
        owner.stop_about_progress = require("forge.render.generation_progress").watch(result,
          function() return alive() and revision == owner.about_revision end, present_about)
      else present_about() end
    end
    local previous_request = owner.stop_about_request
    owner.stop_about_request = ai_commit.ensure(options.workspace, { ref = "HEAD", force = force == true, ignored_paths = options.ignored_paths and options.ignored_paths() or {}, on_start = accept_about }, accept_about)
    if previous_request then previous_request() end
  end

  function owner.clear_about()
    if not alive() then return end
    if owner.stop_about_progress then owner.stop_about_progress() owner.stop_about_progress = nil end
    owner.about_started = true
    owner.about_revision = (owner.about_revision or 0) + 1
    owner.about = nil
    owner.presentation.about = { state = "none", text = "" }
    ai_commit.clear(options.workspace)
    publish()
  end

  function owner.refocus()
    if not alive() or not owner.about_started or owner.merge then return end
    local config = require("forge.infra.config")
    local settings = config.options or config.defaults
    if settings.about_auto_generate == false then return end
    local source = options.get_about_source()
    if vim.deep_equal(source, owner.about_source) then return end
    if #source.file == 0 then
      owner.clear_about()
      owner.about_source = source
    else
      owner.generate_about(true)
    end
  end

  local function open_commit(action, _, captured)
    require("forge.source_document").open_commit({ workspace = options.workspace, oid = action.oid, window = options.input_window(captured),
      is_current = function() return alive() and options.is_input_current(captured) end })
  end

  local function open_about(_, _, captured)
    if not owner.about or owner.about.state == "none" then owner.generate_about(true) return end
    if owner.about.state == "generating" then return end
    if owner.about.state == "error" then notifications.error(owner.about.error or "Commit message generation failed") return end
    require("forge.source_document").open_about({ workspace = options.workspace, status_document = options.document_id, message = owner.about.message, window = options.input_window(captured),
      is_current = function() return alive() and options.is_input_current(captured) end })
  end

  local function open_pr(_, _, captured, command)
    local started = command and command.started_at or vim.uv.hrtime()
    require("forge.startup_log").write("pr.intent", { load_id = tostring(started), status_document = options.document_id,
      lookup_state = owner.presentation.pr.state, elapsed_us = math.floor((vim.uv.hrtime() - started) / 1000) })
    local target_window = captured and options.input_window(captured) or command.window
    local origin = vim.api.nvim_win_get_buf(target_window)
    local revision = owner.revision
    local function current()
      return alive(revision) and vim.api.nvim_win_is_valid(target_window)
        and vim.api.nvim_win_get_buf(target_window) == origin
        and (not captured or options.is_input_current(captured))
    end
    local function create(confirmed)
      if not current() then return end
      local function open_creation()
        if current() then
          vim.api.nvim_win_call(target_window, function() require("github.open_pr").open({ cwd = options.workspace }) end)
        end
      end
      if confirmed then open_creation() else confirm_create_pull_request(open_creation) end
    end
    if owner.presentation.pr.state == "fetching" then
      owner.pending_pr = { window = target_window, review = command and command.review,
        origin = origin, started_at = started }
      return
    end
    if owner.presentation.pr.state == "error" or owner.presentation.pr.state == "unavailable" then
      notifications.error("Pull request lookup is " .. owner.presentation.pr.state)
      return
    end
    if not owner.pr then
      create()
      return
    end
    local pr = assert(owner.pr)
    local function open()
      if not current() then return end
      vim.api.nvim_win_call(target_window, function()
        local commands = require("forge.views.commands")
        local open = command and command.review and commands.open_review or commands.open_pr
        owner.pr_view = open(pr, { cwd = options.workspace, window = target_window, started_at = started })
      end)
    end
    if owner.presentation.pr.state == "closed" then
      require("forge.infra.choice_popup").open({ title = "Closed pull request", relative = "editor", min_width = 38,
        options = { { key = control_keys.open_closed, value = "open", label = "Open closed PR #" .. tostring(pr.number) }, { key = control_keys.create_draft, value = "create", label = "Create a new draft PR" } },
        on_choice = function(choice) if choice == "open" then open() elseif choice == "create" then create(true) end end })
    else open() end
  end

  function owner.open_pull_request(window, review)
    if alive() then open_pr(nil, nil, nil, { window = window, review = review }) end
  end

  function owner.refresh(refresh)
    if not alive() then return end
    refresh = refresh or {}
    cancel_lookup()
    owner.revision = owner.revision + 1
    local revision = owner.revision
    owner.info = assert(options.get_info(), "Missing native status context")
    local merge_changed = adopt_merge(owner.info.merge)
    local lookup_started = vim.uv.hrtime()
    local function accept_pr(pr, presentation, result)
      owner.pr, owner.presentation.pr = pr, presentation
      if not result then publish() return end
      owner.cancel_pr = nil
      require("forge.startup_log").write("pr.lookup.complete", { status_document = options.document_id, revision = revision,
        elapsed_us = math.floor((vim.uv.hrtime() - lookup_started) / 1000), ok = result.ok })
      if result.ok and owner.pr_view and owner.pr_view.active and pr and pr.snapshot
        and owner.pr_view.number == pr.number then
        require("forge.review_document").refresh_snapshot(owner.pr_view, pr.snapshot)
      end
      if result.error then notifications.error("Status pull request lookup failed: " .. tostring(result.error)) end
      publish()
      local pending = owner.pending_pr
      owner.pending_pr = nil
      if pending and vim.api.nvim_win_is_valid(pending.window)
        and vim.api.nvim_win_get_buf(pending.window) == pending.origin then open_pr(nil, nil, nil, pending) end
    end
    local config = require("forge.infra.config")
    local settings = config.options or config.defaults
    owner.cancel_pr = M.lookup_pr(options.workspace, owner.info, function() return alive(revision) end, accept_pr)
    if settings.about_auto_generate ~= false and not owner.about_started and not owner.merge then
      owner.generate_about(merge_changed or refresh.force)
    end
  end

  function owner.activate(target_id)
    if not alive() then return end
    local captured, capture_error = options.capture_input(target_id)
    if not captured then notifications.error(capture_error or "Status context input is unavailable") return end
    context_request({ operation = "action", input = captured }, function(action, failure)
      if not alive() then return end
      if failure then notifications.error("Status context action failed: " .. failure) return end
      if not action then return end
      if not options.is_input_current(captured) then return end
      local handler = ({ commit = options.open_commit or open_commit, pull_request = options.open_pr or open_pr, about = options.open_about or open_about, issues = options.edit_issues })[action.kind]
      if not handler then notifications.error("Status context action is unavailable: " .. tostring(action.kind)) return end
      local edit_input
      if action.kind == "issues" then
        edit_input, capture_error = options.capture_input(target_id, captured)
        if not edit_input then notifications.error(capture_error or "Issues edit input is unavailable") return end
      end
      handler(action, owner, edit_input or captured)
    end)
  end

  function owner.save_issues(captured, text, callback)
    if not alive() then return end
    context_request({ operation = "issues", input = captured, text = text }, function(outcome, failure)
      if failure then
        notifications.error("Issues save failed: " .. failure)
        if callback then callback(false, failure) end
        return
      end
      local targets = type(outcome) == "table" and type(outcome.target) == "table" and outcome.target or {}
      local known = #targets > 0
      for _, target in ipairs(targets) do
        if type(target) ~= "table" or not ({ completed = true, rejected = true, not_started = true })[target.completion] then known = false end
      end
      if type(outcome) ~= "table" or not outcome.success then notifications.error("Issues save failed, repository refresh is required") end
      if known and outcome.operation_id then
        rpc.repository_write({ operation = "acknowledge", operation_id = outcome.operation_id }, function(_, acknowledge_error)
          if acknowledge_error then notifications.error("Issues receipt acknowledgement failed: " .. acknowledge_error) end
        end)
      end
      if alive() and options.refresh_status then options.refresh_status() end
      if callback then callback(known and outcome.success == true, outcome) end
    end)
  end

  function owner.close()
    owner.closed = true
    if owner.stop_about_request then owner.stop_about_request() owner.stop_about_request = nil end
    if owner.stop_about_progress then owner.stop_about_progress() owner.stop_about_progress = nil end
    cancel_lookup()
    owner.pending_pr = nil
    owner.closed = true
    owner.revision = owner.revision + 1
  end
  local initial_info = options.get_info and options.get_info()
  if initial_info then adopt_merge(initial_info.merge) end
  return owner
end

return M
