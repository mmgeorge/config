// Resolve Vitest from the configured package, since this helper lives in a temporary directory.
import { readFile } from "node:fs/promises"
import { createRequire } from "node:module"
import { resolve } from "node:path"
import { pathToFileURL } from "node:url"
import ForgeVitestReporter from "./reporter.mjs"

const require = createRequire(resolve("package.json"))
const { createVitest } = await import(pathToFileURL(require.resolve("vitest/node")))
const ids = new Set(JSON.parse(await readFile(new URL("./ids.json", import.meta.url), "utf8")))
const reporter = new ForgeVitestReporter(ids)
const vitest = await createVitest("test", {
  watch: false,
  browser: { headless: true },
  includeTaskLocation: true,
  reporters: ["default", reporter],
})

try {
  await vitest.standalone()
  const selected = await selectCases().catch(async error => {
    await reporter.selectionFailed(error)
    throw error
  })
  await vitest.runTestSpecifications(selected)
} finally {
  await vitest.close()
}

async function selectCases() {
  const { testModules, unhandledErrors } = await vitest.collectTests(await vitest.globTestSpecifications())
  const errors = [...unhandledErrors, ...testModules.flatMap(module => module.errors())]
  if (errors.length) throw new AggregateError(errors, "Vitest collection failed")

  const missing = new Set(ids)
  const modules = []
  const selected = []
  for (const module of testModules) {
    const testIds = []
    for (const test of module.children.allTests()) {
      const id = `case:${test.id}`
      if (!ids.has(id)) continue
      if (!missing.delete(id)) throw new Error(`Ambiguous Vitest case ID: ${id}`)
      testIds.push(test.id)
    }
    if (testIds.length) {
      modules.push(module)
      selected.push(module.project.createSpecification(module.moduleId, { testIds }))
    }
  }
  if (missing.size) throw new Error(`Unknown Vitest case IDs: ${[...missing].join(", ")}`)
  reporter.selectModules(modules)
  return selected
}
