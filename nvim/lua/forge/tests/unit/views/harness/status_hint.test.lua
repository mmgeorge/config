local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local T = MiniTest.new_set({ hooks = isolation.hooks() })

T["thought_uses_space_after_controls"] = function()
  local commands = require("forge.shared.view_command_set").new()
  require("forge.shared.view_command_set").register(commands, "cancel", function() end)
  local hint = require("forge.views.harness.status_hint")
  local snapshot = { block = { { text = { "Working · 42s", "Reviewing 界界界 diagnostics" }, metadata = {
    status = { row = 0, animated = true, hint = "working" },
    thought = { { start = { row = 1, column = 0 }, ["end"] = { row = 1, column = #"Reviewing 界界界 diagnostics" } } },
  } } } }
  local full = hint.compose(snapshot, {}, commands, 120)
  MiniTest.expect.equality(full.lines, { "  Working · 42s · <C-c> cancel │ Reviewing 界界界 diagnostics" })
  local control = "  Working · 42s · <C-c> cancel"
  local width = vim.fn.strdisplaywidth(control .. " │ Reviewing 界…")
  local narrow = hint.compose(snapshot, {}, commands, width)
  MiniTest.expect.equality(narrow.lines, { control .. " │ Reviewing 界…" })
  MiniTest.expect.equality(vim.fn.strdisplaywidth(narrow.lines[1]), width)
  MiniTest.expect.equality(hint.compose(snapshot, {}, commands, vim.fn.strdisplaywidth(control)).lines, { control })
  MiniTest.expect.equality(full.animated, 0)
  MiniTest.expect.equality(full.highlights[2].capture, "ForgeHarnessCommentary")
  MiniTest.expect.equality(snapshot.block[1].text[2], "Reviewing 界界界 diagnostics")
end

T["status_omits_running_terminal_counts"] = function()
  local commands = require("forge.shared.view_command_set").new()
  local hint = require("forge.views.harness.status_hint")
  local snapshot = { block = { { text = { "Working · 42s", "└─ Checking" },
    metadata = { status = { row = 0, animated = true } } } } }
  local inventory = { supported = true, terminal = { { id = "a" }, { id = "b" }, { id = "c" } } }
  local context = { background_terminals = inventory }
  MiniTest.expect.equality(hint.compose(snapshot, context, commands).lines,
    { "  Working · 42s", "  └─ Checking" })
  inventory.terminal = { { id = "a" } }
  MiniTest.expect.equality(hint.compose({ block = {} }, context, commands).lines, {})
end


T["agent_thought_stays_on_its_row_and_clips_to_width"] = function()
  local commands = require("forge.shared.view_command_set").new()
  local hint = require("forge.views.harness.status_hint")
  local row = "└─ ⠋ 4s explorer │ 2/2 tools · 1.0 s │ Reading 界界界 the admission queue"
  local column = #"└─ ⠋ 4s explorer │ 2/2 tools · 1.0 s │ "
  local snapshot = { block = { { text = { "Agents · 1 running", row, "Root preview" }, metadata = {
    status = { row = 0, animated = true },
    thought = {
      { start = { row = 1, column = column }, ["end"] = { row = 1, column = #row } },
      { start = { row = 2, column = 0 }, ["end"] = { row = 2, column = #"Root preview" } },
    },
  } } } }
  local full = hint.compose(snapshot, {}, commands, 200)
  MiniTest.expect.equality(full.lines, {
    "  Agents · 1 running │ Root preview",
    "  " .. row,
  })
  local agent_highlight = vim.iter(full.highlights):find(function(highlight)
    return highlight.capture == "ForgeHarnessAgentThought"
  end)
  MiniTest.expect.equality({ agent_highlight.row, agent_highlight.column, agent_highlight.end_column },
    { 1, column + 2, #full.lines[2] })
  local head = "  └─ ⠋ 4s explorer │ 2/2 tools · 1.0 s │ "
  local width = vim.fn.strdisplaywidth(head .. "Reading 界…")
  local narrow = hint.compose(snapshot, {}, commands, width)
  MiniTest.expect.equality(narrow.lines[2], head .. "Reading 界…")
  MiniTest.expect.equality(vim.fn.strdisplaywidth(narrow.lines[2]), width)
  local cramped = hint.compose(snapshot, {}, commands, vim.fn.strdisplaywidth(head))
  MiniTest.expect.equality(cramped.lines[2], "  └─ ⠋ 4s explorer │ 2/2 tools · 1.0 s")
end

T["notice_follows_the_status_row_below_staged_input"] = function()
  local commands = require("forge.shared.view_command_set").new()
  local hint = require("forge.views.harness.status_hint")
  local snapshot = { block = {
    { text = { "Queued follow-up inputs", "└─ Then summarize it" } },
    { text = { "" } },
    { text = { "Paused" }, metadata = { status = { row = 0, animated = false } } },
  } }
  local content = hint.compose(snapshot, { status_notice = { text = "Provider health is degraded" } }, commands, 80)
  MiniTest.expect.equality(content.lines, {
    "  Queued follow-up inputs", "  └─ Then summarize it", "  ", "  Paused", "  Provider health is degraded",
  })
  MiniTest.expect.equality(content.animated, nil)
  local animated = hint.compose(snapshot, { status_notice = { text = "Reconnecting", animated = true } }, commands, 80)
  MiniTest.expect.equality(animated.animated, 4)
end

T["clipped_thought_preserves_inline_styles"] = function()
  local path = "nvim/lua/forge/tests/fixtures/protocol/status-agents.json"
  local snapshot = vim.fn.json_decode(table.concat(vim.fn.readfile(path), "\n"))
  local block = snapshot.block[1]
  local root = block.metadata.thought[2]
  block.text[6] = "界ting on the explorers."
  block.metadata.decoration[#block.metadata.decoration + 1] = {
    range = root, priority = 110, capture = "@markup.italic",
  }
  local child = block.metadata.thought[1]
  block.text[3] = block.text[3]:sub(1, child.start.column) .. "界" .. block.text[3]:sub(child.start.column + 4)
  local commands = require("forge.shared.view_command_set").new()
  require("forge.shared.view_command_set").register(commands, "cancel", function() end)
  local head = "  " .. block.text[3]:sub(1, child.start.column)
  local width = vim.fn.strdisplaywidth(head .. "界…")
  local content = require("forge.views.harness.status_hint").compose(snapshot, {}, commands, width)
  local phase = "  Working · 44s · <C-c> cancel │ "
  MiniTest.expect.equality(content.lines[1], phase .. block.text[6])
  MiniTest.expect.equality(content.lines[3], head .. "界…")
  local style = {}
  for _, highlight in ipairs(content.highlights) do
    if highlight.capture:find("@markup", 1, true) then
      style[#style + 1] = { highlight.row, highlight.column, highlight.end_column, highlight.capture, highlight.priority }
    end
  end
  MiniTest.expect.equality(style, {
    { 0, #phase, #content.lines[1], "@markup.italic", 110 },
    { 2, #head, #head + #"界", "@markup.strong", 110 },
  })
end

return T
