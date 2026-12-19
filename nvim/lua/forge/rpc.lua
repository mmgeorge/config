---Typed asynchronous host operations. Bootstrap and flow control belong to the transport.
local names = require("forge.rpc.method")
local bind = require("forge.rpc.bind")
local M = require("forge.rpc.repository")
M.active = require("forge.rpc.active")
M.session = require("forge.rpc.session")
M.github = require("forge.rpc.github")

---Expose the registered method for request tracing and mock dispatch.
---@param operation function
---@return string
function M.method_name(operation)
  return assert(names[operation], "Unknown Forge RPC operation")
end

---@class ForgeRpcProfiles
---@field capabilities { discovery: boolean }
---@field sources table[]
---@field document? { profiles: table<string, { enabled: boolean, description: string }>, default_profile?: string }
---@field error? string

---@class ForgeRpcTrace
---@field level string
---@field path? string
---@field rejected_record_count integer

---@class ForgeRpcSettings
---@field revision integer
---@field desired? table
---@field models? table[]
---@field skill_catalog? table[]
---@field mcp_catalog? table[]
---@field provider_features? table[]

---@class ForgeRpcResourceChange
---@field name string
---@field enabled boolean
---@field scope? ForgeResourceScope
---@field resource_id? string

---@class ForgeRpcImport
---@field revision integer
---@field fingerprint string
---@field candidate {id:string, name:string, blocked?:string}[]

---@class ForgeRpcSettingsReceipt
---@field state "saved"|"completed"|"failed"|"outcome_unknown"
---@field revision? integer
---@field id? string

---@type fun(session_id:string?, params:{reported?:boolean}, callback:fun(result:ForgeRpcProfiles?, failure:string?, detail:ForgeRpcError?), progress?:function):integer?
M.agent_profile_get = bind("agent.profile.get")

---@type fun(session_id:string?, params:{id?:string, set_mode?:string, provider?:string, model?:string, history?:string}, callback:fun(result:ForgeRpcProfiles?, failure:string?, detail:ForgeRpcError?), progress?:function):integer?
M.agent_profile_save = bind("agent.profile.save")

---@type fun(session_id:string?, params:{level:string, default_only?:boolean}, callback:fun(result:ForgeRpcTrace?, failure:string?, detail:ForgeRpcError?), progress?:function):integer?
M.host_trace_configure = bind("host.trace.configure")

---@type fun(session_id:string?, params:{}, callback:fun(result:ForgeRpcTrace?, failure:string?, detail:ForgeRpcError?), progress?:function):integer?
M.host_trace_status = bind("host.trace.status")

---@type fun(params:{}, callback:fun(result:{syntax:table<string, integer>, git:{repositories:integer, line_counts:integer}, diff:{analyses:integer}, plan:table<string, integer>}?, failure:string?, detail:ForgeRpcError?), progress?:function):integer?
M.cache_usage = bind("cache.usage")

---@type fun(session_id:string?, params:{}, callback:fun(result:{path:string, source:string}?, failure:string?, detail:ForgeRpcError?), progress?:function):integer?
M.permissions_document_open = bind("permissions.document.open")

---@type fun(session_id:string?, params:{source:string}, callback:fun(result:{path:string, source:string}?, failure:string?, detail:ForgeRpcError?), progress?:function):integer?
M.permissions_document_save = bind("permissions.document.save")

---@type fun(session_id:string?, params:{provider:string}, callback:fun(result:ForgeModelJump[]?, failure:string?, detail:ForgeRpcError?), progress?:function):integer?
M.provider_model_jumplist_get = bind("provider.model.jumplist.get")

---@type fun(session_id:string?, params:{provider:string, expected:ForgeModelJump[], entries:ForgeModelJump[]}, callback:fun(result:ForgeModelJump[]?, failure:string?, detail:ForgeRpcError?), progress?:function):integer?
M.provider_model_jumplist_set = bind("provider.model.jumplist.set")

---@type fun(session_id:string?, params:{provider:string}, callback:fun(result:string[]?, failure:string?, detail:ForgeRpcError?), progress?:function):integer?
M.provider_model_pin_list = bind("provider.model.pin.list")

---@type fun(session_id:string?, params:{provider:string, model:string, pinned:boolean}, callback:fun(result:string[]?, failure:string?, detail:ForgeRpcError?), progress?:function):integer?
M.provider_model_pin_set = bind("provider.model.pin.set")

---@type fun(params:{}, callback:fun(result:ForgeHarnessProviderRegistry?, failure:string?, detail:ForgeRpcError?), progress?:function):integer?
M.provider_registry_list = bind("provider.registry.list")

---@type fun(session_id:string?, params:{workspace?:string, provider?:string, include_models?:boolean, include_skills?:boolean, include_mcp?:boolean, provider_features_only?:boolean}, callback:fun(result:ForgeRpcSettings?, failure:string?, detail:ForgeRpcError?), progress?:function):integer?
M.settings_get = bind("settings.get")

---@type fun(session_id:string?, params:{expected_revision:integer, provider?:string, workspace?:string, scope?:string, operation_id?:string}, callback:fun(result:ForgeRpcSettingsReceipt?, failure:string?, detail:ForgeRpcError?), progress?:function):integer?
M.settings_update = bind("settings.update")

---@type fun(params:{data_root?:string}, callback:fun(result:{provider?:string}?, failure:string?, detail:ForgeRpcError?), progress?:function):integer?
M.settings_provider_get = bind("settings.provider.get")

---@type fun(params:{provider:string}, callback:fun(result:{provider?:string}?, failure:string?, detail:ForgeRpcError?), progress?:function):integer?
M.settings_provider_set = bind("settings.provider.set")

---@type fun(session_id:string?, params:ForgeRpcResourceChange, callback:fun(result:ForgeRpcSettingsReceipt?, failure:string?, detail:ForgeRpcError?), progress?:function):integer?
M.settings_skill_set_enabled = bind("settings.skill.set_enabled")

---@type fun(session_id:string?, params:ForgeRpcResourceChange, callback:fun(result:ForgeRpcSettingsReceipt?, failure:string?, detail:ForgeRpcError?), progress?:function):integer?
M.settings_mcp_set_enabled = bind("settings.mcp.set_enabled")

---@type fun(session_id:string?, params:{provider?:string, workspace?:string, kind:string, source:string, scope?:string}, callback:fun(result:ForgeRpcImport?, failure:string?, detail:ForgeRpcError?), progress?:function):integer?
M.settings_import_preview = bind("settings.import.preview")

---@type fun(session_id:string?, params:{provider?:string, kind:string, source:string, fingerprint:string, selected:string[], expected_revision:integer}, callback:fun(result:ForgeRpcSettingsReceipt?, failure:string?, detail:ForgeRpcError?), progress?:function):integer?
M.settings_import_apply = bind("settings.import.apply")

return M
