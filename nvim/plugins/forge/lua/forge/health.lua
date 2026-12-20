--- `:checkhealth forge`: reports the optional integrations Forge detects at runtime.
local M = {}

function M.check()
  vim.health.start("Markdown math (optional)")
  local command = require("forge.integrations.markdown_math").host_command()
  if command then
    vim.health.ok("Forge can convert generated Markdown math using " .. command[2])
  else
    vim.health.info("Forge displays formula source until Node and the Markdown math converter are available.")
  end
end

return M
