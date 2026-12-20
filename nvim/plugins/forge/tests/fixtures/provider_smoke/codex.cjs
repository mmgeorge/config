// Offline Codex app-server peer for one Forge smoke turn.
const { createHash } = require("node:crypto");
const { createServer } = require("node:http");

const endpoint = new URL(process.argv[process.argv.indexOf("--listen") + 1]);
if (endpoint.protocol !== "ws:" || endpoint.hostname !== "127.0.0.1" || !endpoint.port) {
  throw new Error("Expected a Codex WebSocket listener on IPv4 loopback");
}

const threadId = "forge-smoke-thread";
const turnId = "forge-smoke-turn";
let submitted = false;

function handle(socket, { id, method, params }) {
  const reply = (result) => writeFrame(socket, 1, JSON.stringify({ id, result }));
  const notify = (method, fields) => writeFrame(socket, 1, JSON.stringify({ method, params: { threadId, ...fields } }));
  switch (method) {
    case "initialize":
      return reply({ userAgent: "codex/0.167.0" });
    case "initialized":
      return;
    case "config/read":
    case "skills/extraRoots/set":
    case "thread/inject_items":
    case "thread/name/set":
      return reply({});
    case "skills/list":
    case "thread/backgroundTerminals/list":
    case "thread/loaded/list":
      return reply({ data: [] });
    case "model/list":
      return reply({
        data: [{
          model: "native-model",
          isDefault: true,
          supportedReasoningEfforts: [{ reasoningEffort: "low" }],
          defaultReasoningEffort: "low",
        }],
      });
    case "thread/start":
      return reply({ thread: { id: threadId } });
    case "thread/unsubscribe":
      return reply({ status: "unsubscribed" });
    case "turn/start": {
      if (submitted || params.threadId !== threadId ||
          !params.input.some((entry) => entry.type === "text" && entry.text.includes("FORGE_SMOKE_PROMPT"))) {
        throw new Error("Expected one smoke prompt on the opened Codex thread");
      }
      submitted = true;
      reply({ turn: { id: turnId } });
      notify("turn/started", { turn: { id: turnId, status: "inProgress" } });
      notify("item/completed", {
        turnId,
        item: { id: "forge-smoke-answer", type: "agentMessage", phase: "final_answer", text: "FORGE_SMOKE_REPLY_codex" },
      });
      notify("turn/completed", { turn: { id: turnId, status: "completed" } });
      return;
    }
    default:
      throw new Error(`Unexpected Codex method: ${method}`);
  }
}

function writeFrame(socket, opcode, data) {
  const payload = Buffer.from(data);
  let header;
  if (payload.length <= 125) {
    header = Buffer.from([0x80 | opcode, payload.length]);
  } else {
    header = Buffer.from([0x80 | opcode, 126, 0, 0]);
    header.writeUInt16BE(payload.length, 2);
  }
  socket.write(Buffer.concat([header, payload]));
}

function connect(request, socket, head) {
  const accept = createHash("sha1")
    .update(request.headers["sec-websocket-key"] + "258EAFA5-E914-47DA-95CA-C5AB0DC85B11")
    .digest("base64");
  socket.write([
    "HTTP/1.1 101 Switching Protocols",
    "Upgrade: websocket",
    "Connection: Upgrade",
    `Sec-WebSocket-Accept: ${accept}`,
    "",
    "",
  ].join("\r\n"));

  // The adapter sends complete masked messages. TCP may split or coalesce them.
  let pending = Buffer.alloc(0);
  function read(chunk) {
    pending = Buffer.concat([pending, chunk]);
    while (pending.length >= 2) {
      const opcode = pending[0] & 0x0f;
      if ((pending[0] & 0xf0) !== 0x80 || (pending[1] & 0x80) === 0) {
        throw new Error("Expected an unfragmented masked Codex WebSocket frame");
      }
      let count = pending[1] & 0x7f;
      const maskOffset = count === 127 ? 10 : count === 126 ? 4 : 2;
      const payloadOffset = maskOffset + 4;
      if (pending.length < payloadOffset) return;
      if (count === 127) count = Number(pending.readBigUInt64BE(2));
      else if (count === 126) count = pending.readUInt16BE(2);
      if (!Number.isSafeInteger(count)) throw new Error("Invalid Codex WebSocket payload length");
      const end = payloadOffset + count;
      if (pending.length < end) return;
      const mask = pending.subarray(maskOffset, payloadOffset);
      const payload = pending.subarray(payloadOffset, end);
      pending = pending.subarray(end);
      for (let index = 0; index < payload.length; index++) payload[index] ^= mask[index % 4];

      if (opcode === 8) {
        writeFrame(socket, 8, payload);
        socket.end();
        return;
      }
      if (opcode === 9) writeFrame(socket, 10, payload);
      else if (opcode === 1) handle(socket, JSON.parse(payload.toString("utf8")));
      else if (opcode !== 10) throw new Error(`Unexpected Codex WebSocket opcode: ${opcode}`);
    }
  }
  socket.on("error", (error) => {
    if (error.code !== "ECONNRESET" && error.code !== "EPIPE") throw error;
  });
  socket.on("data", read);
  read(head);
}

createServer().on("upgrade", connect).listen(Number(endpoint.port), endpoint.hostname);
