local M = {}

--- Load the same scopes before opening Status or a worktree dialog.
function M.load(workspace, ready)
  local paths = {
    require("forge.infra.user_config").settings,
    vim.fs.joinpath(vim.fn.expand("~"), ".forge", "config.toml"),
    vim.fs.joinpath(workspace or vim.fn.getcwd(), ".forge", "config.toml"),
  }
  if not vim.iter(paths):any(function(path) return vim.uv.fs_stat(path) ~= nil end) then
    return ready({})
  end
  require("forge.rpc").repository_preferences({ paths = paths }, function(settings, failure)
    if failure then require("forge.infra.notifications").error(failure, "Forge config") end
    ready(settings or {})
  end)
end

function M.apply(opening, settings)
  local structural = settings.tree_sitter_diff ~= false
  local delimiters = settings.diff_delimiters ~= false
  local extractions = settings.diff_extractions ~= false
  local hide_references = settings.hide_rename_references == true
  if structural or not delimiters or not extractions or hide_references then
    opening.diff_view = { presentation = "full", visibility = "all", tree_sitter_diff = structural,
      hide_delimiter_changes = not delimiters or nil, disable_extractions = not extractions or nil }
    if hide_references then opening.diff_view.hide_rename_references = true end
  end
end

return M
