local rust_sidecar = require("rust_sidecar")
local plugin_root = rust_sidecar.runtime_root(debug.getinfo(1, "S").source:sub(2))

---@class ForgeBuilder: RustSidecarBuilder
---@field for_profile fun(profile: 'dev'|'release'): RustSidecarBuilder Stable builder with independent build state for the requested profile. Rejects unknown profiles.

---@type table<string, RustSidecarBuilder>
local builder_by_profile = {}
for _, profile in ipairs({ "dev", "release" }) do
  builder_by_profile[profile] = rust_sidecar.new({
    crate_name = "forge",
    binary_target = "forge",
    locked = true,
    profile = profile,
    crate_dir = function()
      return vim.fs.joinpath(plugin_root, "rust")
    end,
  })
end

local builder = assert(builder_by_profile[vim.g.forge_build_profile or "dev"],
  "Forge build profile must be dev or release")
---@cast builder ForgeBuilder

---Return the stable builder for a profile without changing runtime selection.
---@param profile 'dev'|'release'
---@return RustSidecarBuilder
function builder.for_profile(profile)
  return assert(builder_by_profile[profile], "Forge build profile must be dev or release")
end

---Acquire the selected host executable. Release the lease after exit or an abandoned launch.
---@param callback fun(lease?: RustSidecarLease, failure?: string)
function builder.acquire_executable(callback)
  local log = require("forge.startup_log")
  local started = vim.uv.hrtime()
  local function located(result)
    log.write("host.binary.result", { ok = result.ok, path = result.path, error = result.message,
      elapsed_ms = math.floor((vim.uv.hrtime() - started) / 1e6) })
    if not result.ok or not result.path then
      callback(nil, result.message or "Forge executable is unavailable")
      return
    end
    local lease_started = vim.uv.hrtime()
    builder.acquire(result.path, function(lease, failure)
      log.write("host.lease.finished", { error = failure,
        elapsed_ms = math.floor((vim.uv.hrtime() - lease_started) / 1e6),
        source = lease and lease.source_path, binary = lease and lease.path,
        cache_hit = lease and lease.cache_hit, cache_key = lease and lease.cache_key,
        file_bytes = lease and lease.file_bytes, copy_ms = lease and lease.copy_ms,
        pin_ms = lease and lease.pin_ms, lookup_ms = lease and lease.lookup_ms })
      callback(lease, failure)
    end)
  end
  builder.ensure(function(result)
    if vim.in_fast_event() then vim.schedule(function() located(result) end) else located(result) end
  end)
end

return builder
