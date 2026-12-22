// Offline Copilot SDK peer for Forge integration tests.
const { promptAction, record, releaseSiblingTurns } = require("./conversation.cjs");
const version = "1.0.129";
const protocolVersion = 4;
const timestamp = "2026-11-02T00:00:00Z";
const sessions = new Map();
const held = new Map();
let pending = Buffer.alloc(0);

function writeFrame(message) {
  const body = JSON.stringify({ jsonrpc: "2.0", ...message });
  process.stdout.write(`Content-Length: ${Buffer.byteLength(body)}\r\n\r\n${body}`);
}

function publishTurn(sessionId, turnId, phase) {
  // Copilot binds the accepted message to a native turn through its user event.
  const events = [
    ["user", "user.message", { messageId: `input-${turnId}`, turnId }],
    ["start", "assistant.turn_start", { turnId }],
    ["answer", "assistant.message", {
      messageId: `reply-${turnId}`,
      content: "FORGE_SMOKE_REPLY_copilot",
      phase: "final_answer",
    }],
    ["end", "assistant.turn_end", { turnId }],
    ["idle", "session.idle", {}],
  ];
  let parentId;
  for (const [name, type, data] of events) {
    const id = `${process.pid}-${name}-${turnId}`;
    const opening = name === "user" || name === "start";
    if (opening !== (phase === "opening")) {
      parentId = id;
      continue;
    }
    writeFrame({
      method: "session.event",
      params: { sessionId, event: { id, timestamp, parentId, type, data } },
    });
    parentId = id;
  }
}

function handleRequest({ id, method, params = {} }) {
  record("request", method);
  // JSON-RPC notifications do not receive responses.
  if (id === undefined) return;
  const reply = (result) => writeFrame({ id, result });
  const reject = (code, message) => writeFrame({ id, error: { code, message } });
  switch (method) {
    case "connect":
      return reply({ ok: true, protocolVersion, version });
    case "ping":
      return reply({ protocolVersion, timestamp, message: params.message ?? "" });
    case "status.get":
      return reply({ version });
    case "models.list":
      return reply({ models: [
        { id: "auto", name: "Auto", capabilities: {} },
        { id: "smoke-model", name: "Smoke model", capabilities: {} },
      ] })
    case "mcp.discover":
    case "session.mcp.listConfigured":
      return reply({ servers: [] });
    case "session.create":
    case "session.resume":
      if (typeof params.sessionId !== "string" || !params.sessionId) {
        return reject(-32602, "Expected the session ID supplied by Forge");
      }
      if (sessions.has(params.sessionId)) return reject(-32602, "Session already registered");
      sessions.set(params.sessionId, 0);
      reply({ sessionId: params.sessionId, workspacePath: process.cwd() });
      record(method === "session.resume" ? "resume" : "open", params.sessionId);
      return;
    case "session.instructions.getSources":
      return reply({ sources: [] });
    case "session.skills.list":
      return reply({ skills: [] });
    case "session.tasks.list":
      return reply({ tasks: [] });
    case "session.eventLog.tail":
      return reply({ cursor: "before-input" });
    case "session.eventLog.read":
      return reply({ events: [], cursor: "at-tip", cursorStatus: "ok", hasMore: false });
    case "session.plan.readSqlTodosWithDependencies":
      return reply({ rows: [], dependencies: [] });
    case "session.detach":
    case "session.destroy":
      sessions.delete(params.sessionId);
      reply({ success: true });
      record("close", params.sessionId);
      releaseSiblingTurns(held, params.sessionId);
      return;
    case "session.model.switchTo":
      return reply({ status: "applied", deferred: false, modelId: params.modelId });
    case "session.options.update":
      return reply({ success: true });
    case "session.skills.reload":
    case "session.delete":
    case "session.name.set":
    case "session.tasks.refresh":
    case "session.queue.setDrainPaused":
      return reply({});
    case "session.send": {
      const { sessionId } = params;
      if (!sessions.has(sessionId)
          || typeof params.prompt !== "string" || !params.prompt.includes("FORGE_SMOKE_PROMPT")) {
        return reject(-32602, "Expected a smoke prompt for the opened Copilot session");
      }
      const sequence = sessions.get(sessionId) + 1;
      sessions.set(sessionId, sequence);
      const turnId = String(sequence);
      const action = promptAction(params.prompt);
      if (action === "crash") {
        record("crash", sessionId);
        process.exit(89);
      }
      reply({ messageId: `input-${turnId}` });
      publishTurn(sessionId, turnId, "opening");
      record("turn", sessionId);
      const complete = () => publishTurn(sessionId, turnId, "completion");
      if (action === "hold") {
        held.set(sessionId, complete);
        return;
      }
      return complete();
    }
    default:
      return reject(-32601, `Unexpected Copilot smoke method ${method}`);
  }
}

process.stdin.on("data", (chunk) => {
  pending = Buffer.concat([pending, chunk]);
  // A stream chunk may split a UTF-8 character or hold several complete frames.
  while (true) {
    const headerEnd = pending.indexOf("\r\n\r\n");
    if (headerEnd < 0) return;
    const header = pending.toString("ascii", 0, headerEnd);
    const length = /^Content-Length: (\d+)$/im.exec(header);
    if (!length) throw new Error("Invalid Copilot smoke frame header");
    const bodyStart = headerEnd + 4;
    const bodyEnd = bodyStart + Number(length[1]);
    if (pending.length < bodyEnd) return;
    const request = JSON.parse(pending.toString("utf8", bodyStart, bodyEnd));
    pending = pending.subarray(bodyEnd);
    handleRequest(request);
  }
});

process.stdin.on("end", () => {
  if (pending.length) throw new Error("Truncated Copilot smoke frame");
});
