local MiniTest = require("mini.test")
local eq = MiniTest.expect.equality
local temp = dofile("nvim/plugins/forge/tests/support/temp.lua")
local stub = dofile("nvim/plugins/forge/tests/support/stub.lua")
local mock_client = dofile("nvim/plugins/forge/tests/support/mock_client.lua")
local T = MiniTest.new_set()

local function open()
  local root = temp.directory("orchard")
  local directory = root .. "/.forge/issues/actions"
  vim.fn.mkdir(directory, "p")
  vim.fn.writefile({ "Compare fruit." }, directory .. "/compare.md")
  vim.fn.writefile({ "Ignore" }, directory .. "/note.txt")
  local host = mock_client.new()
  host:respond(require("forge.rpc").repository_status_context, { root = root, source = root })
  local item = { repo = "farm/trees", number = 31, url = "https://example.org/farm/trees/issues/31" }
  local job = {}
  stub(require("github.gh"), "_backend", { system_async = function(_, _, done)
    job.loaded = true
    done({ code = 0, stdout = vim.json.encode({ number = 31, url = item.url, title = "Pears",
      comments = { { body = "Look at the leaves" } } }) })
  end })
  stub(require("forge.views.status.worktree"), "for_issue", function(_, _, _, prompt) job.prompt = prompt end)
  local _, parent = require("forge.infra.popup_window").open({ title = "Fruit", zindex = 90, height = 3, width = 40 })
  job.parent = parent
  require("github.issue_actions").open(root, item, function() return true end)
  return job
end

T["cancelling the foreground action leaves the issue selected"] = function()
  local job = open()
  eq(vim.api.nvim_win_get_config(0).zindex > vim.api.nvim_win_get_config(job.parent).zindex, true)
  vim.api.nvim_feedkeys(vim.keycode("<Esc>"), "mx", false)
  eq(vim.api.nvim_get_current_win(), job.parent)
  eq(job.loaded, nil)
end

T["selecting a Markdown action includes the current issue discussion"] = function()
  local job = open()
  vim.api.nvim_feedkeys(vim.keycode("<CR>"), "mx", false)
  eq(vim.startswith(job.prompt, "Compare fruit."), true)
  eq(job.prompt:find("Look at the leaves", 1, true) ~= nil, true)
end

return T
