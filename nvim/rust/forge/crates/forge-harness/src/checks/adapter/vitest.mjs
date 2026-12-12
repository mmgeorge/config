import { once } from "node:events"
import { createConnection } from "node:net"
import { isAbsolute, relative, resolve, sep } from "node:path"

export default class ForgeVitestReporter {
  #ids
  #selectedModules
  #socket
  #failure
  #finished = new Set()
  #vitest
  #planned = false
  #workspace = process.env.FORGE_VITEST_WORKSPACE
  #file = process.env.FORGE_VITEST_FILE

  constructor(ids) {
    this.#ids = ids instanceof Set ? ids : undefined
  }

  async onInit(vitest) {
    this.#vitest = vitest
    const socket = createConnection(process.env.FORGE_VITEST_ENDPOINT)
    socket.on("error", (error) => { this.#failure = error })
    this.#socket = socket
    await once(socket, "connect")
    // A Vitest startup failure can bypass onTestRunEnd. The socket must not keep Node alive.
    socket.unref()
    await this.#send({ token: process.env.FORGE_VITEST_TOKEN })
    await this.#send({ event: "phase", name: "discover" })
  }

  async selectionFailed(error) {
    await this.#send({ event: "error", message: error.message ?? String(error) })
    await this.#end()
  }

  selectModules(modules) {
    this.#selectedModules = modules
  }

  async onTestRunStart(specifications) {
    if (this.#selectedModules) {
      for (const module of this.#selectedModules) await this.#announceModule(module)
      await this.#beginExecution()
      return
    }
    // Vitest's CLI treats file arguments as substrings. Reject any widened selection before it runs.
    if (this.#file && specifications.some((spec) => resolve(spec.moduleId) !== this.#file)) {
      const message = `Vitest's file filter selected files other than ${this.#file}`
      await this.#send({ event: "error", message })
      await this.#end()
      throw new Error(message)
    }
    if (specifications.length === 0) {
      await this.#send({ event: "error", message: "The selection matched no Vitest files" })
      return
    }
    // With one module the normal collection hook already precedes every case.
    if (specifications.length === 1) return

    // Runtime collection includes generated and skipped cases. Static parsing does not.
    const { testModules, unhandledErrors } = await this.#vitest.collectTests(specifications)
    const errors = [...unhandledErrors, ...testModules.flatMap(module => module.errors())]
    if (errors.length !== 0) {
      const message = errors.map(error => error.message ?? String(error)).join("\n")
      await this.#send({ event: "error", message })
      await this.#end()
      throw new Error(message)
    }
    for (const module of testModules) await this.#announceModule(module)
    await this.#beginExecution()
  }

  async onTestModuleCollected(module) {
    if (this.#planned) return
    await this.#announceModule(module)
    await this.#beginExecution()
  }

  async #beginExecution() {
    this.#planned = true
    await this.#send({ event: "collection_finished" })
    await this.#send({ event: "phase", name: "run" })
  }

  async #announceModule(module) {
    const path = this.#relativePath(module.moduleId)
    const parent = `module:${module.id}`
    const items = [{ id: parent, label: path ?? module.relativeModuleId, path }]
    for (const test of module.children.allTests()) {
      if (this.#ids && !this.#ids.has(`case:${test.id}`)) continue
      items.push({
        id: `case:${test.id}`,
        parent,
        label: test.fullName,
        name: test.fullName,
        case: true,
        path,
        line: path ? test.location?.line : undefined,
      })
    }
    await this.#send({ event: "collected", items })
  }

  async onTestCaseReady(test) {
    const id = `case:${test.id}`
    if (this.#ids && !this.#ids.has(id)) {
      if (test.result().state === "skipped") return
      throw new Error(`Unexpected Vitest case: ${id}`)
    }
    if (this.#finished.has(id) || test.result().state === "skipped") return
    await this.#send({ event: "started", id })
  }

  async onTestCaseResult(test) {
    const id = `case:${test.id}`
    if (this.#ids && !this.#ids.has(id)) {
      if (test.result().state === "skipped" || test.result().state === "pending") return
      throw new Error(`Unexpected Vitest result: ${id}`)
    }
    const result = test.result()
    if (result.state === "pending" || this.#finished.has(id)) return
    this.#finished.add(id)
    const duration = test.diagnostic()?.duration
    await this.#send({
      event: "finished",
      id,
      status: result.state,
      duration_ms: Number.isFinite(duration) && duration >= 0 ? Math.round(duration) : undefined,
      failures: (result.errors ?? []).map((error) => ({
        message: error.message ?? String(error),
      })),
    })
  }

  async onTestModuleEnd(module) {
    for (const test of module.children.allTests()) {
      await this.onTestCaseResult(test)
    }
    const errors = module.errors()
    if (errors.length !== 0) {
      await this.#send({
        event: "error",
        message: `${module.relativeModuleId}: ${errors.map((error) => error.message ?? String(error)).join("\n")}`,
      })
    }
  }

  async onTestRunEnd(_modules, errors, reason) {
    if (errors.length !== 0 || reason === "interrupted") {
      await this.#send({
        event: "error",
        message: errors.length !== 0
          ? errors.map((error) => error.message ?? String(error)).join("\n")
          : "Vitest interrupted the run",
      })
    }
    await this.#end()
  }

  #relativePath(file) {
    if (!isAbsolute(file)) return undefined
    const path = relative(this.#workspace, file)
    if (!path || isAbsolute(path) || path === ".." || path.startsWith(`..${sep}`)) return undefined
    return path.split(sep).join("/")
  }

  #send(record) {
    if (this.#failure) return Promise.reject(this.#failure)
    return new Promise((resolve, reject) => {
      this.#socket.write(`${JSON.stringify(record)}\n`, (error) => error ? reject(error) : resolve())
    })
  }

  async #end() {
    await this.#send({ event: "complete" })
    this.#socket.end()
  }
}
