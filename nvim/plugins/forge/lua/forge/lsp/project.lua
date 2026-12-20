---Workspace keys describe project layout. Neovim owns server configurations.
local M = {}

M.languages = {
  rust = { manifest = "Cargo.toml", filetypes = { "rust" } },
  typescript = {
    manifest = "package.json",
    filetypes = { "typescript", "javascript", "typescriptreact", "javascriptreact" },
  },
  lua = { filetypes = { "lua" } },
}

---@type table<string, string>
M.by_manifest = {}
local manifests = {}
for language, project in pairs(M.languages) do
  if project.manifest then
    M.by_manifest[project.manifest] = language
    for _, filetype in ipairs(project.filetypes) do manifests[filetype] = project.manifest end
  end
end

-- Embedded web servers also use a package manifest as a startup anchor.
for _, filetype in ipairs({ "vue", "svelte", "astro", "htmlangular" }) do
  manifests[filetype] = M.languages.typescript.manifest
end

---@param config vim.lsp.Config
---@return string?
function M.manifest(config)
  for _, filetype in ipairs(config.filetypes or {}) do
    if manifests[filetype] then return manifests[filetype] end
  end
end

return M
