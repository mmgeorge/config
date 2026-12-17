import assert from "node:assert/strict"
import { randomUUID } from "node:crypto"
import { once } from "node:events"
import { createServer } from "node:net"
import { join } from "node:path"
import ForgeVitestReporter from "../../src/vitest.mjs"

const directory = process.argv[2]
const file = join(directory, "shared.spec.ts")
const endpoint = process.platform === "win32"
  ? `\\\\.\\pipe\\forge-vitest-${randomUUID()}`
  : join(directory, "fixture.sock")
process.env.FORGE_VITEST_ENDPOINT = endpoint
process.env.FORGE_VITEST_TOKEN = randomUUID()
process.env.FORGE_VITEST_WORKSPACE = directory

async function observeRun(specifications, scope) {
  const server = createServer()
  server.listen(endpoint)
  await once(server, "listening")
  const received = once(server, "connection").then(async ([socket]) => {
    let text = ""
    socket.setEncoding("utf8")
    for await (const chunk of socket) text += chunk
    return text.trimEnd().split("\n").map(line => JSON.parse(line))
  })
  const reporter = new ForgeVitestReporter()
  try {
    const modules = specifications.map(spec => {
      const test = {
        id: `${spec.taskId}-case`,
        fullName: spec.name ?? "same test",
        result: () => ({ state: "passed" }),
        diagnostic: () => ({ duration: 1 }),
      }
      const tests = [test]
      if (spec.sibling) tests.push({ ...test, id: test.id + "-sibling", fullName: spec.sibling })
      return {
        id: spec.taskId, moduleId: spec.moduleId, children: { allTests: () => tests },
        project: { createSpecification: (moduleId, options) => ({ ...spec, moduleId, ...options }) },
        errors: () => [],
      }
    })
    await reporter.onInit({
      globTestSpecifications: async () => specifications,
      collectTests: async selected => {
        assert.ok(selected.length > 1, "one module should not require a separate collection pass")
        const testModules = modules.filter(module => selected.some(spec => spec.taskId === module.id))
        return { testModules, unhandledErrors: [] }
      },
    })
    const selected = scope ? await reporter.select(scope).catch(async error => {
      await reporter.selectionFailed(error)
      const records = await received
      assert.deepEqual(records.slice(1).map(record => record.event), ["phase", "error", "complete"])
      throw error
    }) : specifications
    await reporter.onTestRunStart(selected)
    for (const module of modules) {
      if (!selected.some(spec => spec.taskId === module.id)) continue
      await reporter.onTestModuleCollected(module)
      const [test] = module.children.allTests()
      await reporter.onTestCaseReady(test)
      await reporter.onTestCaseResult(test)
    }
    await reporter.onTestRunEnd([], [], "passed")
    const records = await received
    return {
      selected,
      phases: records.map(record => record.event === "phase" ? record.name : record.event).filter(Boolean),
      cases: records.flatMap(record => record.items ?? []).filter(item => item.case).map(item => item.id),
    }
  } finally {
    server.close()
    await once(server, "close")
  }
}

const spec = { taskId: "project-a", moduleId: file }
assert.deepEqual((await observeRun([spec])).phases, [
  "discover", "collected", "collection_finished", "run", "started", "finished", "complete",
])
const secondProject = { taskId: "project-b", moduleId: file }
assert.deepEqual((await observeRun([spec, secondProject])).phases, [
  "discover", "collected", "collected", "collection_finished", "run",
  "started", "finished", "started", "finished", "complete",
])

const other = { taskId: "other", moduleId: join(directory, "other.spec.ts"), name: "cart > buy" }
const similar = { taskId: "similar", moduleId: file + "x", name: "suite > literal123" }
const files = [spec, secondProject, other, similar]
const exact = await observeRun(files, { type: "files", values: [file, other.moduleId, file] })
assert.deepEqual(exact.selected, [spec, secondProject, other])
assert.deepEqual(exact.cases, ["case:project-a-case", "case:project-b-case", "case:other-case"])
await assert.rejects(observeRun(files, { type: "files", values: [file, file + ".missing"] }), /Unknown Vitest files/)

const literal = { ...spec, name: "suite > literal.*", sibling: "suite > unrelated" }
const tests = [literal, similar, other]
const filtered = await observeRun(tests, { type: "filters", values: ["literal.*", "suite > literal.", "cart"] })
assert.deepEqual(filtered.selected, [
  { ...literal, testIds: ["project-a-case"] },
  { ...other, testIds: ["other-case"] },
])
assert.deepEqual(filtered.cases, ["case:project-a-case", "case:other-case"])
await assert.rejects(observeRun(tests, { type: "filters", values: ["cart", "CART"] }), /Unmatched Vitest filters: CART/)
const byId = await observeRun(tests, { type: "cases", values: ["case:other-case"] })
assert.deepEqual(byId.cases, ["case:other-case"])
await assert.rejects(observeRun(tests, { type: "cases", values: ["case:absent"] }), /Unknown Vitest case IDs/)
