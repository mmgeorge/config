local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local buffer = dofile("nvim/lua/forge/tests/support/buffer.lua")
local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
local wait_until = dofile("nvim/lua/forge/tests/support/wait.lua")
local eq = MiniTest.expect.equality

local T = MiniTest.new_set({ hooks = isolation.hooks() })

T["pasted_files_are_ordered_composer_metadata"] = function()
  local attachment = require("forge.views.harness.attachment")
  local request_list = {}
  local original_stat = vim.uv.fs_stat
  stub(vim.uv, "fs_stat", function(path, callback)
    if not callback then return original_stat(path) end
    request_list[#request_list + 1] = { path = path, callback = callback }
  end)
  local redraw_count = 0
  stub(vim.api, "nvim__redraw", function(options)
    if options.statusline then redraw_count = redraw_count + 1 end
  end)
  local composer = buffer.scratch()
  vim.api.nvim_set_current_buf(composer)
  local resize_count = 0
  attachment.attach(composer, function() resize_count = resize_count + 1 end)
  local first, second = "C:/shots/my image.png", "C:/shots/report.pdf"
  vim.api.nvim_paste('"' .. first .. '" "' .. second .. '"', false, -1)
  eq(request_list[1].path, first)
  eq(attachment.pending(composer), true)
  request_list[1].callback(nil, { type = "file" })
  wait_until(function() return #request_list == 2 end, "second attachment check did not start")
  eq(request_list[2].path, second)
  request_list[2].callback(nil, { type = "file" })
  wait_until(function() return not attachment.pending(composer) end, "attachment selection did not finish")

  eq(attachment.capture(composer), { text = " ", attachments = { first, second } })
  eq(redraw_count, 2)
  eq(resize_count, 2)
  local namespace = vim.api.nvim_get_namespaces().ForgeHarnessAttachment
  local marks = vim.api.nvim_buf_get_extmarks(composer, namespace, 0, -1, { details = true })
  eq(marks[1][4].virt_lines, {
    { { "my image.png", "ForgeHarnessAttachmentLabel" } },
    { { "report.pdf", "ForgeHarnessAttachmentLabel" } },
  })

  buffer.set(composer, "prompt")
  attachment.restore(composer, { "C:/missing.txt", first })
  eq(attachment.capture(composer), {
    text = "prompt", attachments = { "C:/missing.txt", first },
  })
  eq(#request_list, 2)
  attachment.restore(composer, {})
  eq(attachment.capture(composer).attachments, {})
  eq(buffer.text(composer), "prompt")
end

T["stale_and_missing_path_checks_keep_the_draft"] = function()
  local attachment = require("forge.views.harness.attachment")
  local selected
  local original_stat = vim.uv.fs_stat
  stub(vim.uv, "fs_stat", function(path, callback)
    if not callback then return original_stat(path) end
    selected = callback
  end)
  local composer = buffer.scratch()
  vim.api.nvim_set_current_buf(composer)
  attachment.attach(composer, function() end)
  vim.api.nvim_paste("/plan explain this", false, -1)
  selected("ENOENT: missing", nil)
  wait_until(function() return not attachment.pending(composer) end, "missing path check did not finish")
  eq(attachment.capture(composer), { text = "/plan explain this", attachments = {} })

  buffer.set(composer, "")
  vim.api.nvim_paste("file:///C:/shots/my%20image.png", false, -1)
  buffer.set(composer, "newer draft")
  selected(nil, { type = "file" })
  wait_until(function() return not attachment.pending(composer) end, "stale path check did not finish")
  eq(attachment.capture(composer), { text = "newer draft", attachments = {} })
end

return T
