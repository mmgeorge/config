import { fileURLToPath } from "node:url"
import vue from "@vitejs/plugin-vue"
import { defineConfig } from "vite"

const files = [".", "../../json/integration/network.json", "../../data/levels.csv"]

export default defineConfig({
  plugins: [vue()],
  server: {
    fs: {
      allow: files.map(file => fileURLToPath(new URL(file, import.meta.url))),
    },
  },
})
