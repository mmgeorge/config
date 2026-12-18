local M = {}

local icons = {
  open = { " ", "ForgeStatusOpenPR" },
  draft = { " ", "ForgePickerHint" },
  merged = { " ", "ForgeStatusMerged" },
  closed = { " ", "ForgeStatusClosedPR" },
}

---@param summary? {state:string,text:string,draft?:boolean}
---@return string, string[][]
function M.pull_request(summary)
  if not summary or summary.state == "none" then return "", {} end
  local icon = icons[summary.draft and "draft" or summary.state]
  local title = vim.fn.strtrans(summary.text:match("[^\n]*") or "")
  return icon[1] .. title, { icon, { title, "ForgeStatusPR" } }
end

---@param commit string
---@param subject? string
---@return string, string[][]
function M.head(commit, subject)
  local short = commit:sub(1, 7)
  local text = subject and (short .. " " .. vim.fn.strtrans(subject)) or short
  return text, { { short, "ForgeStatusObjectId" } }
end

return M
