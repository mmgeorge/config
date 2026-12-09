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

  eq(buffer.text(composer), "[Image #1] [File #2]")
  local captured = attachment.capture(composer)
  eq(captured.text, " ")
  eq(captured.attachments, { first, second })
  eq(captured.placement, { { offset = 0, label = "[Image #1]" }, { offset = 1, label = "[File #2]" } })
  eq(redraw_count, 2)
  eq(resize_count, 2)
  local namespace = vim.api.nvim_get_namespaces().ForgeHarnessAttachment
  local marks = vim.api.nvim_buf_get_extmarks(composer, namespace, 0, -1, { details = true })
  eq(marks[1][4].hl_group, "ForgeHarnessAttachmentLabel")

  buffer.set(composer, "prompt")
  attachment.restore(composer, { "C:/missing.txt", first })
  captured = attachment.capture(composer)
  eq(captured.text, "prompt")
  eq(captured.attachments, { "C:/missing.txt", first })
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

T["inline_labels_keep_source_identity_through_edit_and_undo"] = function()
  local child = MiniTest.new_child_neovim()
  child.start({ "-u", "NONE", "-i", "NONE", "--noplugin" })
  MiniTest.finally(function() pcall(child.stop) end)
  child.lua([[
    vim.opt.runtimepath:prepend(vim.fn.getcwd() .. "/nvim")
    local attachment = require("forge.views.harness.attachment")
    attachment.attach(vim.api.nvim_get_current_buf(), function() end)
    attachment.restore(vim.api.nvim_get_current_buf(), { "C:/source.png" })
    _G.attachment_paths = function()
      return attachment.capture(vim.api.nvim_get_current_buf()).attachments
    end
  ]])
  local function paths()
    return child.lua_get("_G.attachment_paths()")
  end
  local path = "C:/source.png"
  child.type_keys("0y$$p")
  wait_until(function() return #paths() == 2 end, "put did not bind the copied label")
  eq(paths(), { path, path })
  child.type_keys("0d10l")
  eq(paths(), { path })
  child.type_keys("u")
  eq(paths(), { path, path })
  child.type_keys("0d10l$p")
  wait_until(function() return #paths() == 2 end, "put did not bind the cut label")
  eq(paths(), { path, path })
  child.type_keys("0x")
  eq(paths(), { path })
  child.type_keys("u")
  eq(paths(), { path, path })
end

T["manually_typed_labels_remain_prose"] = function()
  local attachment = require("forge.views.harness.attachment")
  local composer = buffer.scratch()
  buffer.set(composer, "[Image #1]")
  attachment.attach(composer, function() end)
  attachment.restore(composer, { "C:/source.png" })
  eq(buffer.text(composer), "[Image #1][Image #1]")
  eq(attachment.capture(composer), {
    text = "[Image #1]",
    attachments = { "C:/source.png" },
    placement = { { offset = 10, label = "[Image #1]" } },
  })
end

return T
