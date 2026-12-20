// Offline Claude Code stream-json peer for one Forge smoke prompt.
const { randomUUID } = require('node:crypto')
const { createInterface } = require('node:readline')

const version = '2.1.317'
const model = 'claude-haiku-5-5'
const replyText = 'FORGE_SMOKE_REPLY_claude'

if (process.argv.includes('--version', 2)) {
  process.stdout.write(`${version} (Claude Code)\n`)
} else {
  const input = createInterface({ input: process.stdin, crlfDelay: Infinity })
  input.on('line', (line) => {
    const frame = JSON.parse(line)
    if (frame.type === 'control_request') {
      answerControl(frame)
    } else if (frame.type === 'user' && frame.message.content.some(
      (block) => block.type === 'text' && block.text.includes('FORGE_SMOKE_PROMPT'),
    )) {
      answerPrompt(frame.uuid)
    }
  })
}

function answerControl(frame) {
  let response = {}
  if (frame.request.subtype === 'initialize') {
    response = {
      models: [
        { value: 'default', displayName: 'Default', supportedEffortLevels: ['low', 'high'] },
        { value: 'haiku', displayName: 'Haiku', supportedEffortLevels: ['low', 'high'] },
      ],
      commands: [],
      claude_code_version: version,
    }
  } else if (frame.request.subtype === 'get_context_usage') {
    response = { totalTokens: 1, maxTokens: 200000 }
  } else if (frame.request.subtype === 'mcp_status') {
    response = { mcpServers: [] }
  }
  write({
    type: 'control_response',
    response: { subtype: 'success', request_id: frame.request_id, response },
  })
}

function answerPrompt(promptId) {
  const message = {
    id: 'msg_forge_smoke',
    type: 'message',
    role: 'assistant',
    model,
    content: [],
    usage: { input_tokens: 1, output_tokens: 0 },
  }
  const usage = { input_tokens: 1, output_tokens: 2 }

  // Bind the native answer to the user frame before publishing assistant text.
  lifecycle(promptId, 'queued')
  lifecycle(promptId, 'started')
  stream(message.id, { type: 'message_start', message })
  stream(message.id, {
    type: 'content_block_start',
    index: 0,
    content_block: { type: 'text', text: '' },
  })
  stream(message.id, {
    type: 'content_block_delta',
    index: 0,
    delta: { type: 'text_delta', text: replyText },
  })
  write({
    type: 'assistant',
    message: { ...message, content: [{ type: 'text', text: replyText }], usage },
    parent_tool_use_id: null,
    uuid: randomUUID(),
  })
  stream(message.id, { type: 'content_block_stop', index: 0 })
  stream(message.id, { type: 'message_delta', delta: { stop_reason: 'end_turn' }, usage })
  stream(message.id, { type: 'message_stop' })
  lifecycle(promptId, 'completed')
  write({
    type: 'result',
    subtype: 'success',
    is_error: false,
    uuid: randomUUID(),
    duration_ms: 10,
    num_turns: 1,
    result: '',
    stop_reason: 'end_turn',
    usage,
  })
}

function lifecycle(promptId, state) {
  write({ type: 'command_lifecycle', command_uuid: promptId, state, uuid: randomUUID() })
}

function stream(messageId, event) {
  write({
    type: 'stream_event',
    event,
    parent_tool_use_id: null,
    uuid: randomUUID(),
    api_message_id: messageId,
  })
}

function write(frame) {
  process.stdout.write(JSON.stringify(frame) + '\n')
}
