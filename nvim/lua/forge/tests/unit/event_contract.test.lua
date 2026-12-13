local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
local temp = dofile("nvim/lua/forge/tests/support/temp.lua")
local eq = MiniTest.expect.equality
local T = MiniTest.new_set({ hooks = isolation.hooks() })

-- Install a contract ahead of the checkout so a missing version cannot borrow its fallback.
---@return string
local function contract_runtime()
  local root = temp.directory("forge-runtime")
  local contract = "lua/forge/protocol_contract.json"
  local source = assert(vim.api.nvim_get_runtime_file(contract, false)[1])
  assert(vim.fn.mkdir(vim.fs.joinpath(root, "lua", "forge"), "p") == 1)
  assert(vim.uv.fs_copyfile(source, vim.fs.joinpath(root, contract)))
  assert(vim.fn.mkdir(vim.fs.joinpath(root, "forge")) == 1)
  vim.opt.runtimepath:prepend(root)
  return vim.fs.joinpath(root, "forge", "protocol-version.txt")
end

T["version follows the contract runtime and stays fixed until module reload"] = function()
  local path = contract_runtime()
  local other = temp.directory("version-only")
  assert(vim.fn.mkdir(vim.fs.joinpath(other, "forge")) == 1)
  assert(vim.fn.writefile({ "17" }, vim.fs.joinpath(other, "forge", "protocol-version.txt")) == 0)
  vim.opt.runtimepath:prepend(other)
  assert(vim.fn.writefile({ "4294967295" }, path) == 0)
  eq(require("forge.protocol").VERSION, 4294967295)
  assert(vim.fn.writefile({ "000" }, path) == 0)
  eq(require("forge.event_contract").version, 4294967295)
  package.loaded["forge.event_contract"] = nil
  package.loaded["forge.protocol"] = nil
  eq(require("forge.protocol").VERSION, 0)
end

T["missing version reports the owning path even when another runtime has one"] = function()
  local path = contract_runtime()
  MiniTest.expect.error(function() require("forge.event_contract") end, vim.pesc(path .. ": missing Forge protocol version"))
end

T["unreadable version reports its path and cause"] = function()
  local path = contract_runtime()
  assert(vim.fn.writefile({ "1" }, path) == 0)
  local open = io.open
  stub(io, "open", function(candidate, mode)
    if candidate == path then return nil, "permission denied" end
    return open(candidate, mode)
  end)
  MiniTest.expect.error(function() require("forge.event_contract") end, vim.pesc(path .. ": permission denied"))
end

T["malformed versions identify the resource and failed validation"] = function()
  local path = contract_runtime()
  for _, contents in ipairs({
    "", "\n", "1", "1\r\n", "1\n2\n", "1\n\n", "+1\n", "-1\n", "1.0\n", " 1\n",
    "4294967296\n", "10000000000\n",
  }) do
    assert(vim.fn.writefile(vim.split(contents, "\n", { plain = true }), path, "b") == 0)
    package.loaded["forge.event_contract"] = nil
    local cause = contents:match("^%d+\n$") and "version exceeds u32" or "expected one unsigned decimal integer followed by LF"
    MiniTest.expect.error(function() require("forge.event_contract") end, vim.pesc(path .. ": " .. cause))
  end
end

return T
