import * as NodeURL from "node:url";
import { defineConfig } from "vite-plus";

export default defineConfig({
  resolve: {
    alias: {
      "~": NodeURL.fileURLToPath(new URL("./builder", import.meta.url)),
    },
  },
  test: {
    environment: "node",
    include: ["builder/**/*.test.ts", "builder/**/*.test.tsx"],
  },
});
