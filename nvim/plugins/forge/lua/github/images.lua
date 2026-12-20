local rpc = require("forge.rpc")
local M = {}

---@class GithubStagedImage
---@field uri string
---@field path string
---@field alt string
---@field digest string

---@class GithubImageDocument : GithubFieldDocument
---@field staged_images? table<string, GithubStagedImage>
---@field uploaded_images? table<string, string>

local extensions = { png = true, jpg = true, jpeg = true, gif = true, webp = true }
local reference = "forge%-image://%x+%f[^%w_./%-]"

---@param document GithubImageDocument
---@param buffer integer
function M.preview(document, buffer)
  require("github.image_preview").attach(buffer, function(text) return M.lookup(document, text) end)
end

---@param lines string[]
---@return string?
local function image_path(lines)
  local path = vim.trim(table.concat(lines, "\n"))
  if path:find("[%z\r\n]") then return end
  local quoted = path:match('^"(.*)"$') or path:match("^'(.*)'$")
  if quoted then path = quoted end
  if path:match("^file://") then
    path = path:gsub("^file://localhost/", "file:///")
    if not path:match("^file:///") then return end
    local ok, decoded = pcall(vim.uri_to_fname, path)
    if not ok then return end
    path = decoded
  elseif not quoted and path:sub(1, 1) == "/" then
    path = path:gsub("\\([ ()])", "%1")
  end
  if path:find("[%z\r\n]") or path:match("^[/\\][/\\]") then return end
  if not path:match("^%a:[/\\]") and not path:match("^/") then return end
  if not extensions[path:lower():match("%.([a-z]+)$")] then return end
  local stat = vim.uv.fs_lstat(path)
  if stat and stat.type == "file" then return path end
end

---Only explicit drops can grant a document access to a file. Never resolve paths from Markdown.
---@param document GithubImageDocument
---@param lines string[]
---@return string?
function M.markdown(document, lines)
  local path = image_path(lines)
  if not path then return end
  -- Neovim passes Lua strings containing NULs to sha256 as Blobs.
  local ok, bytes = pcall(vim.fn.readblob, path)
  if not ok or type(bytes) ~= "string" then return end
  local digest = vim.fn.sha256(bytes)
  local uri = "forge-image://" .. vim.text.hexencode(assert(vim.uv.random(16)))
  local alt = path:match("[^/\\]+$") or "image"
  document.staged_images = document.staged_images or {}
  document.staged_images[uri] = { path = path, alt = alt, uri = uri, digest = digest }
  M.preview(document, document.replica.buffer)
  if document.preview then M.preview(document, document.preview.buffer) end
  return "![" .. alt:gsub("([%[%]\\])", "\\%1") .. "](" .. uri .. ")"
end

---@param document GithubImageDocument
---@param text string Markdown or a rendered link target.
---@return GithubStagedImage[]
function M.lookup(document, text)
  local images = {}
  for uri in text:gmatch(reference) do
    local image = document.staged_images and document.staged_images[uri]
    if image then images[#images + 1] = image end
  end
  for url in text:gmatch("https://github%.com/user%-attachments/assets/[%w%-]+") do
    local image = document.staged_images and document.staged_images[url]
    if image then images[#images + 1] = image end
  end
  return images
end

---Validate the entire save before sending files. Keep confirmed URLs across partial failures.
---@param document GithubImageDocument
---@param texts string[]
---@param done fun(rewritten: string[]?, failure: string?)
function M.prepare(document, texts, done)
  local pending, by_uri = {}, {}
  for _, text in ipairs(texts) do
    local remaining = text:gsub(reference, function(uri)
      local image = document.staged_images and document.staged_images[uri]
      if not image then return uri end
      if not by_uri[uri] then
        pending[#pending + 1] = image
        by_uri[uri] = image.digest
      end
      return ""
    end)
    if remaining:find("forge-image://", 1, true) then
      return done(nil, "Unknown local image. Drop the image again before saving.")
    end
  end
  if #pending == 0 then return done(texts, nil) end
  local repository = document.repository
  if not repository then return done(nil, "Image upload requires a GitHub repository.") end
  document.uploaded_images = document.uploaded_images or {}
  local uploaded = document.uploaded_images
  local function upload(index)
    if document.active == false or document.repository ~= repository then
      return done(nil, "The GitHub document changed during image upload.")
    end
    while pending[index] and uploaded[pending[index].digest] do index = index + 1 end
    local image = pending[index]
    if not image then
      local rewritten = {}
      for i, text in ipairs(texts) do
        rewritten[i] = text:gsub(reference, function(uri) return uploaded[by_uri[uri]] end)
      end
      return done(rewritten, nil)
    end
    rpc.github.issue_document({
      operation = "upload_image", repository = repository, path = image.path, digest = image.digest,
    }, function(result, failure)
      if failure then return done(nil, failure) end
      if type(result) ~= "table" or type(result.url) ~= "string" or not result.url:match("^https://%S+$") then
        return done(nil, "GitHub did not confirm the uploaded image URL.")
      end
      uploaded[image.digest] = result.url
      document.staged_images[result.url] = image
      upload(index + 1)
    end)
  end
  upload(1)
end

---@type table<integer, GithubImageDocument>
local composers = {}
local paste

local function handle_paste(lines, phase, previous)
  local buffer = vim.api.nvim_get_current_buf()
  local document = composers[buffer]
  if phase == 1 or phase == -1 then paste = nil end
  if phase == 1 then
    paste = { buffer = buffer, window = vim.api.nvim_get_current_win(), cursor = vim.api.nvim_win_get_cursor(0),
      tick = vim.api.nvim_buf_get_changedtick(buffer), chunks = {} }
  end
  if phase ~= -1 then
    if not paste or paste.buffer ~= buffer or not document
      or paste.tick ~= vim.api.nvim_buf_get_changedtick(buffer)
      or paste.window ~= vim.api.nvim_get_current_win()
      or not vim.deep_equal(paste.cursor, vim.api.nvim_win_get_cursor(0)) then
      paste = nil
      return false
    end
    table.insert(paste.chunks, table.concat(lines, "\n"))
    if phase ~= 3 then return true end
    lines = vim.split(table.concat(paste.chunks), "\n", { plain = true })
    paste = nil
  end
  local markdown = document and M.markdown(document, lines)
  return previous(markdown and { markdown } or lines, -1)
end

---@param buffer integer
---@param document GithubImageDocument
function M.attach(buffer, document)
  require("forge.shared.paste").register("github_images", function(current)
    return composers[current] ~= nil
  end, handle_paste)
  composers[buffer] = document
  M.preview(document, buffer)
  vim.api.nvim_create_autocmd("BufWipeout", {
    buffer = buffer, once = true,
    callback = function()
      composers[buffer] = nil
      if paste and paste.buffer == buffer then paste = nil end
    end,
  })
  if vim.fn.exists("##Drop") == 1 then
    vim.api.nvim_create_autocmd("Drop", {
      buffer = buffer,
      callback = function(event)
        local files = event.data and event.data.files
        if type(files) ~= "table" or #files ~= 1 then return end
        local markdown = M.markdown(document, files)
        if markdown then vim.api.nvim_paste(markdown, false, -1) end
      end,
    })
  end
end

return M
