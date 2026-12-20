// Resolve Vitest from the configured package, since this helper lives in a temporary directory.
import { readFile } from "node:fs/promises"
import { createRequire } from "node:module"
import { resolve } from "node:path"
import { pathToFileURL } from "node:url"
import ForgeVitestReporter from "./reporter.mjs"

const require = createRequire(resolve("package.json"))
const { createVitest } = await import(pathToFileURL(require.resolve("vitest/node")))
const scope = JSON.parse(await readFile(new URL("./selection.json", import.meta.url), "utf8"))
const reporter = new ForgeVitestReporter()
const vitest = await createVitest("test", {
  watch: false,
  browser: { headless: true },
  includeTaskLocation: true,
  reporters: ["default", reporter],
})

try {
  await vitest.standalone()
  const selected = await reporter.select(scope).catch(async error => {
    await reporter.selectionFailed(error)
    throw error
  })
  await vitest.runTestSpecifications(selected)
} finally {
  await vitest.close()
}
