local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local T = MiniTest.new_set({ hooks = isolation.hooks() })

T["suggestion gutters retain coordinates and the card prefix"] = function()
  local preview = require("forge.render.markdown_preview")
  local result = { block = { text = { "Modified", "call()" }, metadata = { gutter = {
    { position = { row = 1, column = 0 }, priority = 100,
      chunk = { { text = "  5", capture = "ForgeAddLineNr" } } },
  } } } }
  MiniTest.expect.equality(preview.marks(result, 0, 8, 3), {})
  MiniTest.expect.equality(preview.marks(result, 1, 9, 3), {
    { column = 3, options = { priority = 100, virt_text_pos = "inline", virt_text = { { "  5", "ForgeAddLineNr" } } } },
  })
end

return T
