local rpc = require("forge.rpc")
local M = {}

---@param provider string
---@param callback fun(ok: boolean, failure?: string)
function M.save(provider, callback)
  rpc.settings_provider_set({ provider = provider },
    function(_, failure) callback(failure == nil, failure) end)
end

return M
