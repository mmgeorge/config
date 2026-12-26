local MiniTest = require("mini.test")
local buffer = dofile("nvim/plugins/forge/tests/support/buffer.lua")
local isolation = dofile("nvim/plugins/forge/tests/support/isolation.lua")
local mock_client = dofile("nvim/plugins/forge/tests/support/mock_client.lua")
local notify = dofile("nvim/plugins/forge/tests/support/notify.lua")
local stub = dofile("nvim/plugins/forge/tests/support/stub.lua")

local T = MiniTest.new_set({ hooks = isolation.hooks() })
local eq = MiniTest.expect.equality
local method = "repository.status.context"

local function fixture(settings, key)
  local root = vim.fs.joinpath(assert(vim.uv.os_homedir()), "code", "ferrous")
  local source = root .. "/team/previous"
  local checkout = { path = root .. "/team/topic", branch = "team/topic", commit = "a" }
  local flow = {
    host = mock_client.new(), errors = notify.capture({ min_level = vim.log.levels.WARN }),
    info = { workspace = source },
    repository = {
      root = root, source = source, checkouts = { checkout, { path = root .. "/other", commit = "b" } },
      revisions = {
        [checkout.path] = { committed_at = 1700000001, subject = "topic" },
        [root .. "/other"] = { committed_at = 1700000000, subject = "other" },
      },
      bases = {
        { reference = "refs/heads/dev", commit = "a" },
        { reference = "refs/heads/master", commit = "b" },
        { reference = "refs/heads/main", commit = "c" },
        { reference = "refs/remotes/origin/dev", commit = "d" },
      },
    },
    launches = {}, processes = {}, checkout = checkout,
  }
  local config = require("forge.infra.config")
  local options = vim.deepcopy(config.defaults)
  options.worktree.repositories[key or "~/code/ferrous/"] = settings
  config.setup(options)
  stub(require("forge.shared.diff_preferences"), "load", function(_, ready)
    ready({ branch_prefix = "project/" })
  end)
  flow.host:defer(method)
  stub(require("forge.views.status.worktree_sync"), "refresh", function() end)
  stub(require("github.gh"), "open_pulls_async", function() end)
  stub(require("github.gh"), "past_pulls_async", function() end)
  stub(package.loaded, "forge.views.status.status_context", { lookup_pr = function() end })
  stub(package.loaded, "forge.views.status.worktree_terminal", {
    check = function() return flow.unavailable end,
    workspaces = function(done) done(function() return false end) end,
    preflight = function(done) done(flow.unavailable) end,
    open = function(repository, selection, done)
      table.insert(flow.launches, { repository, selection })
      done(flow.launch_error)
    end,
  })
  stub(package.loaded, "forge.views.picker", {
    open = function(spec) flow.picker = spec end,
    close = function() flow.picker = nil end,
  })
  stub(package.loaded, "forge.views.status.dialogs", {
    branch_name = function(prefix, submit, parent)
      flow.prefix, flow.submit, flow.parent = prefix, submit, parent
    end,
  })
  stub(package.loaded, "forge.infra.confirm", {
    open = function(_, retry) flow.retry = retry end,
  })
  stub(vim.fn, "executable", function(program) return program == "python" and 1 or 0 end)
  stub(vim, "system", function(command, options, done)
    table.insert(flow.processes, { command = command, options = options, done = done })
  end)
  function flow.start(action)
    require("forge.views.status.worktree").pick(action or "new", flow.info, vim.api.nvim_get_current_win(),
      function() return not flow.closed end)
  end
  function flow.list(action)
    flow.start(action)
    local request = flow.host:take(method)
    eq(request.spec.params, { operation = action == "open" and "worktree_list" or "worktree_branches", workspace = source })
    flow.repository.tips = {}
    for index, base in ipairs(flow.repository.bases) do
      flow.repository.tips[base.reference] = { committed_at = 1700000000 - index, subject = base.reference }
    end
    request:reply(flow.repository)
    return flow.picker.page_list[flow.picker.initial_page or 1]
  end
  function flow.select(index)
    local page = flow.picker.page_list[flow.picker.initial_page or 1]
    flow.picker.on_confirm({ option = page.option_list[index or page.selected_index] })
  end
  function flow.create()
    flow.list()
    flow.select(1)
    flow.submit(checkout.branch)
    return flow.host:take(method)
  end
  return flow
end

T["uses main then trunk then master and accepts an explicit remote base"] = function()
  local flow = fixture()
  table.insert(flow.repository.bases, { reference = "refs/heads/trunk", commit = "e" })
  eq(flow.list().selected_index, 3)
  table.remove(flow.repository.bases, 3)
  eq(flow.list().selected_index, 3)
  table.remove(flow.repository.bases)
  eq(flow.list().selected_index, 2)
  local config = require("forge.infra.config")
  config.options.worktree.repositories["~/code/ferrous"] = { default_branch = "refs/remotes/origin/dev" }
  eq(flow.list().selected_index, 1)
  flow.select()
  eq(flow.prefix, "project/")
  flow.submit("team/topic")
  local params = flow.host:take(method).spec.params
  eq(params.base, { reference = "refs/remotes/origin/dev", commit = "d" })
  eq(params.source, flow.repository.source)
  eq(params.branch, "team/topic")
end

T["a branch from the current checkout prefers the repository prefix over the saved one"] = function()
  local function created(settings)
    local flow = fixture(settings)
    flow.repository.checkouts[3] = { path = flow.repository.source, branch = "dev", commit = "a" }
    require("forge.views.status.worktree").from_current(flow.repository.source, function(create_branch)
      create_branch("nest", {})
    end)
    flow.host:take(method):reply(flow.repository)
    return flow.host:take(method).spec.params.branch
  end
  eq(created({ branch_prefix = "team/" }), "team/nest")
  eq(created({}), "project/nest")
end

T["does not guess a missing or ambiguous configured branch"] = function()
  local flow = fixture({ default_branch = "origin/dev" })
  eq(flow.list().selected_index, 1)
  table.insert(flow.repository.bases, { reference = "refs/heads/origin/dev", commit = "e" })
  eq(flow.list().selected_index, nil)
  flow.repository.bases = { flow.repository.bases[1] }
  eq(flow.list().selected_index, nil)
end

T["creation and setup use the captured checkout and exact trusted root"] = function()
  local path = vim.fn.has("win32") == 1 and "~/CODE/FERROUS/" or "~/code/ferrous/"
  local flow = fixture({ branch_prefix = "team/", setup = { "python", "~/tools/seed.py", "$HOME & space" } }, path)
  local creation = flow.create()
  eq({ flow.prefix, flow.parent }, { "team/", flow.repository.root })
  eq(#flow.processes, 0)
  creation:reply(flow.checkout)
  local process = flow.processes[1]
  eq(process.command, { "python", vim.fs.joinpath(vim.uv.os_homedir(), "tools/seed.py"), "$HOME & space" })
  eq(process.options.cwd, flow.checkout.path)
  eq(process.options.env, {
    FORGE_REPOSITORY_ROOT = flow.repository.root, FORGE_SOURCE_WORKTREE = flow.repository.source,
    FORGE_WORKTREE_PATH = flow.checkout.path, FORGE_WORKTREE_BRANCH = "team/topic",
  })
  process.done({ code = 0, signal = 0 })
  local verification = flow.host:take(method)
  eq(verification.spec.params.checkout, flow.checkout)
  eq(#flow.launches, 0)
  verification:reply(flow.checkout)
  eq(flow.launches, { { flow.repository.root, flow.checkout } })
end

T["retry verifies the same checkout before repeating only setup"] = function()
  local flow = fixture({ setup = { "python", "seed.py" } })
  flow.create():reply(flow.checkout)
  flow.processes[1].done({ code = 2, signal = 0, stderr = "missing artifact" })
  isolation.drain_scheduled_work()
  local message = flow.errors[1].message
  eq(message:find(flow.checkout.path, 1, true) ~= nil and message:find("missing artifact", 1, true) ~= nil, true)
  eq(#flow.launches, 0)
  flow.retry()
  eq(#flow.processes, 1)
  local retry = flow.host:take(method)
  eq(retry.spec.params.operation, "worktree_verify")
  retry:reply(flow.checkout)
  eq(flow.processes[2].options.cwd, flow.checkout.path)
  flow.processes[2].done({ code = 0, signal = 0 })
  flow.host:take(method):reply(flow.checkout)
  eq(#flow.launches, 1)
  eq(#flow.host.requests, 4)
end

T["only the configured copy paths run between Git creation and setup"] = function()
  local flow = fixture({ copy_paths = { "Cargo.lock", "target/debug/build" }, setup = { "python" } })
  flow.create():reply(flow.checkout)
  local copy = flow.host:take(method)
  eq(copy.spec.params, {
    operation = "worktree_copy", root = flow.repository.root, checkout = flow.checkout,
    copy_paths = { "Cargo.lock", "target/debug/build" },
  })
  eq(#flow.processes + #flow.launches, 0)
  copy:reply(flow.checkout)
  eq(flow.processes[1].options.cwd, flow.checkout.path)
  flow.processes[1].done({ code = 0, signal = 0 })
  flow.host:take(method):reply(flow.checkout)
  eq(#flow.launches, 1)
end

T["a copy failure can retry without repeating creation"] = function()
  local flow = fixture({ copy_paths = { ".bin/mcp" } })
  flow.create():reply(flow.checkout)
  local copy = flow.host:take(method)
  copy:fail("locked file")
  eq(#flow.launches, 0)
  eq(flow.errors[1].message:find("locked file", 1, true) ~= nil, true)
  flow.retry()
  local verify = flow.host:take(method)
  eq(verify.spec.params.operation, "worktree_verify")
  verify:reply(flow.checkout)
  local retry = flow.host:take(method)
  eq(retry.spec.params, copy.spec.params)
  retry:reply(flow.checkout)
  eq(#flow.launches, 1)
end

T["rejects unsafe copy paths before starting creation"] = function()
  local config = require("forge.infra.config")
  for _, path in ipairs({ "../outside", ".git/config", "dir/../escape", "C:\\outside", "/absolute", "" }) do
    local options = vim.deepcopy(config.defaults)
    options.worktree.repositories["~/project"] = { copy_paths = { path } }
    MiniTest.expect.error(function() config.setup(options) end, "copy_paths")
  end
end

T["opening a detached checkout verifies the path and skips copying and setup"] = function()
  local flow = fixture({ copy_paths = { "build" }, setup = { "python" } })
  local recording = mock_client.recording("status-worktrees.json")
  flow.repository.checkouts = recording.checkouts
  flow.repository.revisions = recording.revisions
  local page = flow.list("open")
  local detached = flow.repository.checkouts[2]
  eq(page.option_list[2].id, detached.path)
  eq(page.option_list[2].label, detached.path)
  flow.select(2)
  local verify = flow.host:take(method)
  eq(verify.spec.params.operation, "worktree_verify")
  eq(verify.spec.params.checkout, detached)
  eq(#flow.launches, 0)
  verify:reply(detached)
  eq(flow.launches, { { flow.repository.root, detached } })
  eq(#flow.processes, 0)
end

T["standalone open lists the current directory and drops a reply after a buffer switch"] = function()
  local flow = fixture()
  require("forge.views.status.worktree").open_current()
  local request = flow.host:take(method)
  eq(request.spec.params, { operation = "worktree_list", workspace = vim.fn.getcwd() })

  vim.api.nvim_set_current_buf(buffer.scratch())
  request:reply(flow.repository)
  eq(flow.picker, nil)
end

T["a stale selection never reaches the terminal"] = function()
  local flow = fixture()
  flow.list("open")
  flow.select(1)
  flow.host:take(method):fail("registration changed")
  eq(#flow.launches, 0)
  eq(flow.errors[1].message:find("registration changed", 1, true) ~= nil, true)
end

T["a parent config and a checkout setting cannot authorize setup"] = function()
  local flow = fixture({ setup = { "python" } }, "~/code")
  flow.info.setup = { "python" }
  require("forge.infra.config").options.keymaps.status.worktree_open = "gx"
  flow.launch_error = "launch failed"
  flow.create():reply(flow.checkout)
  eq(#flow.processes, 0)
  eq(#flow.launches, 1)
  eq(flow.errors[1].message:find("gx", 1, true) ~= nil, true)
end

T["no WezTerm prevents listing and losing it before submit prevents creation"] = function()
  local flow = fixture()
  flow.unavailable = "missing WezTerm"
  flow.start()
  flow.host:expect_no_request(method)
  flow.unavailable = nil
  flow.list()
  flow.select()
  flow.unavailable = "missing WezTerm"
  flow.submit("topic")
  eq(#flow.host.requests, 1)
  eq(flow.errors:messages(), { "missing WezTerm", "missing WezTerm" })
end

T["cancelling either prompt or retiring the view leaves Git and WezTerm alone"] = function()
  local flow = fixture()
  flow.list()
  flow.picker = nil
  flow.list()
  flow.select()
  flow.submit(nil)
  flow.closed = true
  flow.submit("topic")
  eq(#flow.host.requests, 2)
  eq(#flow.processes + #flow.launches, 0)
end

return T
