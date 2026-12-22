local M = {}
local configured=false
local prompt_filetypes = {
  ForgeHarnessInput = true,
  ForgePlanCommentInput = true,
  ForgeDiffQuestionInput = true,
}

---@param buffer integer
---@param owner? table
function M.attach(buffer,owner)
  local config=require("forge.infra.config").options.text_correction
  if not config or not vim.api.nvim_buf_is_valid(buffer) then return end
  local explicit=owner~=nil
  local filetype = vim.bo[buffer].filetype
  owner=owner or {kind=filetype=="markdown" and "markdown" or filetype=="gitcommit" and "commit"
    or prompt_filetypes[filetype] and "prompt"
    or (filetype=="text" or filetype=="mail") and "prose" or "source"}
  owner.explicit=explicit
  owner.root=owner.root or vim.b[buffer].forge_workspace or vim.fs.root(vim.api.nvim_buf_get_name(buffer),{ ".git" }) or vim.fn.getcwd()
  if config.enabled then require("forge.text.input").attach(buffer,owner) end
  require("forge.text.harper").attach(buffer,owner)
end

---@param buffer integer
function M.invalidate(buffer)
  if package.loaded["forge.text.input"] then require("forge.text.input").invalidate(buffer) end
  if package.loaded["forge.text.harper"] then require("forge.text.harper").invalidate(buffer) end
end

---@param buffer integer
function M.detach(buffer)
  if package.loaded["forge.text.input"] then require("forge.text.input").detach(buffer) end
  if package.loaded["forge.text.harper"] then require("forge.text.harper").detach(buffer) end
end

local function attach_detected(buffer)
  if not vim.api.nvim_buf_is_loaded(buffer) then return end
  local prompts = package.loaded["forge.shared.prompt"]
  local editor = prompts and prompts.get(buffer)
  if editor then
    M.attach(buffer, { kind = "prompt", root = prompts.workspace(editor) })
    return
  end
  local options = vim.bo[buffer]
  local filetype = options.filetype
  if filetype ~= "" and (options.buftype == "" or prompt_filetypes[filetype]) then M.attach(buffer) end
end

function M.setup()
  require("forge.text.harper").setup()
  if package.loaded["forge.text.input"] then require("forge.text.input").invalidate_all() end
  if not configured then
    configured=true
    local group=vim.api.nvim_create_augroup("ForgeTextCorrection",{clear=true})
    vim.api.nvim_create_autocmd({"FileType","BufEnter","BufReadPost"},{group=group,callback=function(event)
      attach_detected(event.buf)
    end})
    vim.api.nvim_create_autocmd("BufWritePre",{group=group,callback=function(event) M.invalidate(event.buf) end})
    vim.api.nvim_create_autocmd("BufWritePost",{group=group,callback=function(event)
      if require("forge.text.wordlist").invalidate(event.file) then
        if package.loaded["forge.text.input"] then require("forge.text.input").invalidate_all() end
        require("forge.text.harper").refresh_settings()
      end
      local rules=require("forge.text.harper_rules").default_path
      if require("forge.infra.config").options.harper.disabled_rules
        and vim.fs.normalize(vim.fn.resolve(vim.fn.fnamemodify(event.file,":p")))
        == vim.fs.normalize(vim.fn.resolve(vim.fn.fnamemodify(rules,":p"))) then
        require("forge.text.harper").refresh_settings()
      end
    end})
  end
  if not require("forge.infra.config").options.text_correction.enabled then
    if package.loaded["forge.text.input"] then require("forge.text.input").detach_all() end
  end
  for _, buffer in ipairs(vim.api.nvim_list_bufs()) do
    attach_detected(buffer)
  end
end

return M
