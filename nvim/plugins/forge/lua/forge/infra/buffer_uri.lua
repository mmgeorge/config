---Build a Neovim buffer name from a scheme and a document identity.
---A colon in the authority introduces a port. Put composite IDs and paths
---with userinfo delimiters after an empty authority instead.
---@param scheme string
---@param identity string
---@param revision? string
---@return string
return function(scheme, identity, revision)
  local path = vim.uri_encode(identity)
  if path:find("[:@]") or (revision and revision:find("[:@]")) then path = "/" .. path end
  if revision then path = path .. "@" .. vim.uri_encode(revision) end
  return scheme .. "://" .. path
end
