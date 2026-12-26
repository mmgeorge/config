local rpc = require("forge.rpc")
local M = {}
local client = require("forge.client")
local width = require("forge.width")
local editor_instance_id = ("nvim-%d-%s"):format(vim.fn.getpid(), vim.uv.hrtime())
local attachment_sequence = 0

---@class ForgeHarnessAttachmentRequest
---@field editor_instance_id string
---@field request_id string
---@field document_id string
---@field view_id string
---@field width table
---@field viewport_rows integer

---Reserve the identities used by the initial document and its first view.
---@param window integer
---@return ForgeHarnessAttachmentRequest
function M.attachment(window)
  attachment_sequence = attachment_sequence + 1
  local id = editor_instance_id .. ":" .. attachment_sequence
  return {
    editor_instance_id = editor_instance_id, request_id = id,
    document_id = "harness:" .. id, view_id = "view:" .. id,
    width = width.capture(window),
    viewport_rows = vim.api.nvim_win_get_height(window),
  }
end

---Associate a bundled document with the exact view that requested it.
---@param result table
---@param requested ForgeHarnessAttachmentRequest?
---@return boolean
function M.bind_attachment(result, requested)
  if not requested or type(result.attachment) ~= "table" or result.attachment.request_id ~= requested.request_id
    or type(result.attachment.document) ~= "table" or type(result.attachment.input) ~= "table" then return false end
  result.attachment.request = requested
  return true
end

---@param session_id string
---@param requested ForgeHarnessAttachmentRequest
local function close_document(session_id, requested)
  rpc.active.document(session_id, { operation = "close", document = requested.document_id }, function() end)
end

---Release a bound document when its provisional destination disappeared during open.
---@param result table?
---@param requested ForgeHarnessAttachmentRequest?
function M.release_attachment(result, requested)
  if not (requested and result and result.session and result.session.id and type(result.attachment) == "table"
    and result.attachment.request_id == requested.request_id) then return end
  close_document(result.session.id, requested)
end

---Release the document of a saved transcript that no window shows.
---@param result ForgeSavedTranscript
function M.release_saved(result)
  close_document(result.session.id, result.attachment.request)
end

---Keep all callers waiting for the same provider even when the editor reattaches.
---@param state ForgeHarnessViewState
---@param callback? fun(ready: boolean, failure?: string)
function M.when_provider_opened(state, callback)
  if not callback then return end
  if state.provider_ready or state.provider_open_failure then
    callback(state.provider_ready == true, state.provider_open_failure)
    return
  end
  local pending = state.on_provider_opened
  state.on_provider_opened = pending and function(ready, failure)
    pending(ready, failure)
    callback(ready, failure)
  end or callback
end

---@class ForgeHarnessOpenDestination
---@field tab integer
---@field window integer
---@field buffer integer

---@class ForgeHarnessOpenAttempt
---@field destination ForgeHarnessOpenDestination
---@field expected_id? string
---@field render_window? integer
---@field owns_destination? ForgeHarnessOpenCurrent
---@field live fun(result: table)
---@field saved? fun(result: ForgeSavedTranscript) Show the history read when another host runs the session.
---@field open_document? fun(): {document_id: string, view_id: string}? Get the displayed document to read history into.
---@field failed fun(message: string)
---@field abandoned? fun()

---@alias ForgeHarnessOpenCurrent fun(): boolean

---@type table<integer, ForgeHarnessOpenAttempt>
local attempt_by_window = {}

---@param destination ForgeHarnessOpenDestination
---@return boolean
function M.is_displayed(destination)
  return vim.api.nvim_tabpage_is_valid(destination.tab)
    and vim.api.nvim_win_is_valid(destination.window)
    and vim.api.nvim_win_get_tabpage(destination.window) == destination.tab
    and vim.api.nvim_win_get_buf(destination.window) == destination.buffer
end

---@param attempt ForgeHarnessOpenAttempt
---@param initialize boolean
function M.open(attempt, initialize)
  local destination = attempt.destination
  local render_window = attempt.render_window
  if not render_window or not vim.api.nvim_win_is_valid(render_window) then render_window = destination.window end
  local attachment = M.attachment(render_window)
  local previous = attempt_by_window[destination.window]
  attempt_by_window[destination.window] = attempt
  if previous and previous.abandoned then previous.abandoned() end
  -- A launch can advance the generation asynchronously before the initial request has a host.
  -- The client delivers that first reply from its admitted transport. Subsequent detail reads and
  -- rendering belong to the generation captured there.
  local generation = client.host_is_accepting() and client.host_get_generation() or nil
  local function current()
    if attempt_by_window[destination.window] == attempt and M.is_displayed(destination)
      and (not attempt.owns_destination or attempt.owns_destination())
      and (not generation or generation == client.host_get_generation()) then return true end
    if attempt_by_window[destination.window] == attempt then
      attempt_by_window[destination.window] = nil
      if attempt.abandoned then attempt.abandoned() end
    end
    return false
  end
  local function finish(callback, ...)
    attempt_by_window[destination.window] = nil
    callback(...)
  end
  local function receive(result, failure, detail)
    if not current() then
      if not generation or generation == client.host_get_generation() then M.release_attachment(result, attachment) end
      return
    end
    generation = client.host_get_generation()
    if not failure then
      if not (result and result.session and result.session.id
        and (not attempt.expected_id or result.session.id == attempt.expected_id)) then
        M.release_attachment(result, attachment)
        finish(attempt.failed, "Harness returned a different session than requested")
        return
      end
      if not M.bind_attachment(result, attachment) then
        M.release_attachment(result, attachment)
        finish(attempt.failed, "Harness returned a document for a different opening")
        return
      end
      finish(attempt.live, result)
      return
    end
    local conflict = detail and detail.code == "session_lease_conflict" and detail.data
    local target = type(conflict) == "table" and conflict.session_id
    if not attempt.saved or type(target) ~= "string" or target == ""
      or (attempt.expected_id and target ~= attempt.expected_id) then
      finish(attempt.failed, failure)
      return
    end
    local render_window = attempt.render_window
    if not render_window or not vim.api.nvim_win_is_valid(render_window) then render_window = destination.window end
    local requested = M.attachment(render_window)
    local open_document = attempt.open_document and attempt.open_document()
    if open_document then requested = vim.tbl_extend("force", requested, open_document) end
    rpc.session.transcript_get(target, { attachment = requested }, function(saved, read_failure)
      if not current() then
        if saved and not open_document and generation == client.host_get_generation() then close_document(target, requested) end
        return
      end
      if read_failure then
        finish(attempt.failed, read_failure)
      elseif not (saved and saved.session and saved.session.id == target) then
        finish(attempt.failed, "Harness returned a different saved session than requested")
      else
        saved.attachment = { request = requested, document = saved.document }
        finish(attempt.saved, saved)
      end
    end)
  end
  if initialize then
    client.session_initialize(receive, { session_id = attempt.expected_id, attachment = attachment })
  else
    local id = assert(attempt.expected_id)
    rpc.session.resume(id, { session_id = id, attachment = attachment }, receive)
  end
end

---@param destination ForgeHarnessOpenDestination
function M.invalidate(destination)
  local attempt = attempt_by_window[destination.window]
  if attempt and attempt.destination.buffer == destination.buffer then
    attempt_by_window[destination.window] = nil
    if attempt.abandoned then attempt.abandoned() end
  end
end

return M
