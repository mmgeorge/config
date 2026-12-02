local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local T = MiniTest.new_set({ hooks = isolation.hooks() })

T["helper fences cannot create review sections"] = function()
  local review = require("forge.views.harness.check_review")
  local parsed = review.parse(table.concat({
    "Review", "### Helper: source.nu", "````diff", "--- source.nu", "+++ source.nu",
    "@@ -0,0 +1,3 @@", "+```", "+### Check: forged", "+```", "````", "",
  }, "\n"))
  MiniTest.expect.equality(#parsed.sections, 1)
  MiniTest.expect.equality(parsed.sections[1].expanded, false)
  MiniTest.expect.equality(parsed.sections[1].source:find("+### Check: forged", 1, true) ~= nil, true)
  MiniTest.expect.equality(review.parse("ordinary approval detail"), nil)
  MiniTest.expect.equality(review.parse("### Check: incomplete\n```diff\n+content"), nil)
end

T["recorded review retains argument boundaries and shared diff colors"] = function()
  local record = vim.json.decode(table.concat(vim.fn.readfile(
    "nvim/lua/forge/tests/fixtures/protocol/check-approval-review.json"), "\n"))
  local review = require("forge.views.harness.check_review").parse(record.detail)
  MiniTest.expect.equality(#review.sections, 3)
  local content = review.sections[1].content
  local text = table.concat(vim.tbl_map(function(row) return row.text end, content), "\n")
  MiniTest.expect.equality(text:find('"--partition"', 1, true) ~= nil, true)
  MiniTest.expect.equality(text:find('"non-host"', 1, true) ~= nil, true)
  MiniTest.expect.equality(vim.iter(content):any(function(row) return row.group == "ForgeDeleteBg" end), true)
  MiniTest.expect.equality(vim.iter(content):any(function(row) return row.group == "ForgeAddBg" end), true)
end

T["multi-hunk diff content keeps its rows and highlight spans"] = function()
  local source = table.concat({
    "diff --git a/options.nu b/options.nu",
    "--- a/options.nu",
    "+++ b/options.nu",
    "@@ -1,2 +1,3 @@",
    " existing",
    "+first",
    " follows",
    "@@ -8,2 +9,1 @@",
    " before",
    "-last",
    "",
  }, "\n")
  local content = require("forge.views.harness.check_review").diff_content(source)
  local function row(text, group, spans)
    return { text = text, group = group, preformatted = true, spans = vim.tbl_map(function(span)
      return { first = span[1], last = span[2], group = span[3] }
    end, spans) }
  end
  local context = { { 0, 3, "ForgeContextLineNr" }, { 5, 8, "ForgeContextLineNr" } }
  MiniTest.expect.equality(content, {
    row("  1    1    existing", "ForgePickerText", context),
    row("       2  + first", "ForgeAddBg", {
      { 0, 3, "ForgeAddBg" }, { 3, 5, "ForgeAddBg" }, { 5, 8, "ForgeAddLineNr" },
      { 8, 10, "ForgeAddBg" }, { 10, 11, "ForgeAddLineNr" }, { 11, 12, "ForgeAddBg" },
    }),
    row("  2    3    follows", "ForgePickerText", context),
    row("  8    9    before", "ForgePickerText", context),
    row("  9       - last", "ForgeDeleteBg", {
      { 0, 3, "ForgeDeleteLineNr" }, { 3, 5, "ForgeDeleteBg" }, { 5, 8, "ForgeDeleteBg" },
      { 8, 10, "ForgeDeleteBg" }, { 10, 11, "ForgeDeleteLineNr" }, { 11, 12, "ForgeDeleteBg" },
    }),
  })
end

return T
