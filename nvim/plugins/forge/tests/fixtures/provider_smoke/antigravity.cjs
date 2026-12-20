const readline = require('node:readline')
const send = message => process.stdout.write(JSON.stringify({ jsonrpc: '2.0', ...message }) + '\n')

readline.createInterface({ input: process.stdin }).on('line', line => {
  const { id, method, params } = JSON.parse(line)
  if (id === undefined) return
  let result = {}
  if (method === 'initialize') {
    result = {
      protocolVersion: 1,
      agentCapabilities: { loadSession: true, sessionCapabilities: { resume: {}, close: {} }, mcpCapabilities: { http: true } },
      agentInfo: { name: 'fixture', version: '1.5.13' }
    }
  } else if (method === 'session/new') {
    result = {
      sessionId: 'native',
      models: {
        currentModelId: 'smoke-model',
        availableModels: [{ modelId: 'smoke-model', name: 'Smoke model' }]
      }
    }
  } else if (method === 'session/prompt') {
    if (!params.prompt.some(item => item.text?.includes('FORGE_SMOKE_PROMPT'))) throw Error('Missing smoke prompt')
    send({ method: 'session/update', params: { sessionId: 'native', update: {
      sessionUpdate: 'agent_message_chunk', content: { type: 'text', text: 'FORGE_SMOKE_REPLY_antigravity' }
    } } })
    result = { stopReason: 'end_turn' }
  }
  send({ id, result })
})
