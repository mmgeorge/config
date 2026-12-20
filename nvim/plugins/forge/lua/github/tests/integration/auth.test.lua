local MiniTest = require("mini.test")
local eq = MiniTest.expect.equality
local stub = dofile("nvim/plugins/forge/tests/support/stub.lua")
local T = MiniTest.new_set()

local function open(hosts)
  local job = {}
  stub(vim.fn, "executable", function(name) return name == "gh" and 1 or 0 end)
  stub(vim.fn, "jobstart", function(command, options)
    job.command, job.exit = command, options.on_exit
    return 1
  end)
  stub(require("github.gh"), "_backend", {
    system_async = function(_, _, callback)
      callback({ code = 0, stdout = vim.json.encode({ hosts = hosts }) })
    end,
    open_url = function(url)
      job.url = url
      return true
    end,
  })
  require("plugins.github")[1].init()
  vim.cmd.GithubAuth()
  job.buffer = vim.api.nvim_get_current_buf()
  return job
end

local function press(key)
  vim.api.nvim_feedkeys(vim.keycode(key), "mx", false)
end

T["refresh requests only missing scopes and updates the host in place"] = function()
  local account = { state = "success", login = "fern", scopes = "repo, admin:org" }
  local job = open({ ["orchard.example"] = { account }, ["vine.example"] = { { state = "error" } } })
  eq(vim.api.nvim_buf_get_lines(job.buffer, 0, 3, false), {
    "  !  orchard.example   fern", "  ✗  vine.example   Not authenticated", "  +  Add host",
  })
  eq(vim.fn.getline(5), "  Missing: read:project")
  press("<CR>")
  eq(job.command, { "gh", "auth", "refresh", "--hostname", "orchard.example", "--scopes", "read:project" })
  account.scopes = "repo, admin:org, project"
  job.exit(1, 0)
  assert(vim.wait(1000, function() return vim.api.nvim_get_current_buf() == job.buffer end))
  eq(vim.fn.getline(1), "  ✓  orchard.example   fern")
  press("q")
  eq(vim.api.nvim_buf_is_valid(job.buffer), false)
end

T["status icons use the shared palette without coloring host names"] = function()
  local palette = require("theme.palette")
  local job = open({
    ["ash.example"] = { { state = "success", scopes = "repo, read:org, read:project" } },
    ["birch.example"] = { { state = "success", scopes = "repo" } },
    ["cedar.example"] = { { state = "error" } },
  })
  local namespace = vim.api.nvim_get_namespaces().GithubAuth
  local marks = vim.api.nvim_buf_get_extmarks(job.buffer, namespace, 0, -1, { details = true })
  for i, color in ipairs({ palette.green, palette.yellow, palette.red }) do
    local mark = marks[i]
    local icon = vim.api.nvim_buf_get_text(job.buffer, mark[2], mark[3], mark[2], mark[4].end_col, {})
    eq(icon[1], ({ "✓", "!", "✗" })[i])
    eq(vim.api.nvim_get_hl(0, { name = mark[4].hl_group }).fg, tonumber(color:sub(2), 16))
  end
end

T["add host starts browser login with all required permissions"] = function()
  stub(vim.ui, "input", function()
    require("forge.infra.popup_window").open({ title = "Host", width = 30, height = 1, zindex = 80 })
  end)
  local job = open(vim.empty_dict())
  local parent = vim.api.nvim_win_get_config(0)
  eq(vim.fn.getline(1), "  +  Add host")
  press("<CR>")
  eq((vim.api.nvim_win_get_config(0).zindex or 0) > parent.zindex, true)
  vim.api.nvim_set_current_line("garden.example")
  press("<CR>")
  eq(job.command, { "gh", "auth", "login", "--hostname", "garden.example", "--scopes",
    "repo,read:org,read:project", "--web", "--git-protocol", "ssh" })
end

T["environment override opens settings instead of refreshing"] = function()
  local job = open({ ["farm.example"] = { {
    state = "success", login = "elm", tokenSource = "GH_ENTERPRISE_TOKEN", scopes = "repo, read:org",
  } } })
  eq(vim.fn.getline(5), "  GH_ENTERPRISE_TOKEN overrides gh. Update or remove it.")
  press("<CR>")
  eq(job.url, "https://farm.example/settings/tokens")
  eq(job.command, nil)
end

return T
