local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local eq = MiniTest.expect.equality

local T = MiniTest.new_set({ hooks = isolation.hooks() })

T["module_returns_a_provided_submodule"] = function()
  local blocks = { normalize = function(text) return text end }
  package.loaded["markdown_math.blocks"] = blocks
  MiniTest.finally(function() package.loaded["markdown_math.blocks"] = nil end)
  eq(require("forge.integrations.markdown_math").module("blocks"), blocks)
end

T["module_returns_nil_when_markdown_math_is_absent"] = function()
  package.preload["markdown_math.display_handler"] = function() error("module 'markdown_math.display_handler' not found") end
  MiniTest.finally(function() package.preload["markdown_math.display_handler"] = nil end)
  local integration = require("forge.integrations.markdown_math")
  eq(integration.module("display_handler"), nil)
  eq(integration.available(), false)
end

T["rejects_a_transcript_latex_root_before_reading_any_text"] = function()
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local buf = vim.api.nvim_create_buf(false, true)
  local events = {}
  local modules = {
    ["render-markdown.lib.env"] = {},
    ["render-markdown.lib.marks"] = {},
    ["render-markdown.request.context"] = { get = function() return { config = { latex = { enabled = true } } } end },
    ["render-markdown.core.log"] = { add = function(_, name, fields)
      events[#events + 1] = { name, fields }
    end },
    ["render-markdown.state"] = { log_level = "debug" },
    ["markdown_math.block_store"] = { get = function() error("read an unverified region") end },
  }
  for name, value in pairs(modules) do stub(package.loaded, name, value) end
  local handler = dofile("nvim/lua/markdown_math/display_handler.lua")
  local parser = {
    children = function() return {} end,
    included_regions = function() return { { { 1, 0, 3, 5, 0, 20 } } } end,
  }
  stub(vim.treesitter, "get_parser", function() return parser end)
  stub(vim.treesitter, "get_node_text", function() error("read the transcript") end)
  local context = { buf = buf, root = { range = function() return 0, 0, 28894, 8 end } }
  for _ = 1, 2 do eq(handler.latex.parse(context), {}) end
  eq(#events, 1)
  eq(events[1][1], "MathSpanRejected")
  eq(events[1][2].root, { 0, 0, 28894, 8 })
  eq(events[1][2].changedtick, vim.api.nvim_buf_get_changedtick(buf))
end

return T
