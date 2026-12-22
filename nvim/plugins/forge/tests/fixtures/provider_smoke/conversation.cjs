// Allow the stdio integration tests to observe peer processes and exact close boundaries.
const { appendFileSync } = require("node:fs");
const traceArg = process.argv.indexOf("--forge-peer-trace");
const trace = traceArg < 0 ? undefined : process.argv[traceArg + 1];

function record(event, session) {
  if (trace) appendFileSync(trace, JSON.stringify({ event, session, process: process.pid }) + "\n");
}

function promptAction(text) {
  if (text.includes("FORGE_SMOKE_PROMPT_HELD")) return "hold";
  if (text.includes("FORGE_SMOKE_PROMPT_CRASH")) return "crash";
  return "reply";
}

// A held turn completes when the test closes its sibling. Releasing only other sessions
// allows the test to prove that the same peer was still alive while A closed.
function releaseSiblingTurns(turns, closedSession) {
  for (const [session, reply] of turns) {
    if (session === closedSession) continue;
    turns.delete(session);
    reply();
  }
}

module.exports = { record, promptAction, releaseSiblingTurns };
