local temp = dofile("nvim/plugins/forge/tests/support/temp.lua")
local stub = dofile("nvim/plugins/forge/tests/support/stub.lua")
local M = {}

function M.file()
  local path = vim.fs.joinpath(temp.directory("github-images"), "capture.png")
  local bytes = vim.base64.decode(
    "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mNk+A8AAQUBAScY42YAAAAASUVORK5CYII=")
  local file = assert(vim.uv.fs_open(path, "w", 384))
  local written = vim.uv.fs_write(file, bytes, 0)
  assert(vim.uv.fs_close(file))
  assert(written == #bytes)
  return path
end

function M.placements()
  local terminal = require("forge.render.terminal_image")
  local placed = {}
  stub(terminal, "probe", function(done) done(true) end)
  stub(terminal, "measure", function(done) done(8, 16) end)
  stub(terminal, "place", function(image, window, area)
    placed[vim.api.nvim_win_get_buf(window)] = { image.width, image.height, area.visible_rows }
  end)
  return placed
end

return M
