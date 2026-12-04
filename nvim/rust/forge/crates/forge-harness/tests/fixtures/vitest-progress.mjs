import assert from "node:assert/strict"
import { randomUUID } from "node:crypto"
import { once } from "node:events"
import { createServer } from "node:net"
import { join } from "node:path"
import ForgeVitestReporter from "../../src/checks/adapter/vitest.mjs"

const directory = process.argv[2]
const file = join(directory, "shared.spec.ts")
const endpoint = process.platform === "win32"
  ? `\\\\.\\pipe\\forge-vitest-${randomUUID()}`
  : join(directory, "fixture.sock")
process.env.FORGE_VITEST_ENDPOINT = endpoint
process.env.FORGE_VITEST_TOKEN = randomUUID()
process.env.FORGE_VITEST_WORKSPACE = directory
process.env.FORGE_VITEST_FILE = file

async function observeRun(specifications) {
  const server = createServer()
  server.listen(endpoint)
  await once(server, "listening")
  const received = once(server, "connection").then(async ([socket]) => {
    let text = ""
    socket.setEncoding("utf8")
    for await (const chunk of socket) text += chunk
    return text.trimEnd().split("\n").map(line => JSON.parse(line))
  })
  try {
    const reporter = new ForgeVitestReporter()
    const modules = specifications.map(spec => {
      const test = {
        id: `${spec.taskId}-case`,
        fullName: "same test",
        result: () => ({ state: "passed" }),
        diagnostic: () => ({ duration: 1 }),
      }
      return {
        id: spec.taskId, moduleId: spec.moduleId, children: { allTests: () => [test] },
        errors: () => [],
      }
    })
    await reporter.onInit({
      collectTests: async selected => {
        assert.ok(selected.length > 1, "one module should not require a separate collection pass")
        assert.deepEqual(selected, specifications)
        return { testModules: modules, unhandledErrors: [] }
      },
    })
    await reporter.onTestRunStart(specifications)
    for (const module of modules) {
      await reporter.onTestModuleCollected(module)
      const [test] = module.children.allTests()
      await reporter.onTestCaseReady(test)
      await reporter.onTestCaseResult(test)
    }
    await reporter.onTestRunEnd([], [], "passed")
    return (await received).map(record => record.event === "phase" ? record.name : record.event)
      .filter(Boolean)
  } finally {
    server.close()
    await once(server, "close")
  }
}

const spec = { taskId: "project-a", moduleId: file }
assert.deepEqual(await observeRun([spec]), [
  "discover", "collected", "collection_finished", "run", "started", "finished", "complete",
])
assert.deepEqual(await observeRun([spec, { taskId: "project-b", moduleId: file }]), [
  "discover", "collected", "collected", "collection_finished", "run",
  "started", "finished", "started", "finished", "complete",
])
