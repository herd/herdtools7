import react from "@vitejs/plugin-react";
import { fileURLToPath } from "node:url";
import { defineConfig } from "vitest/config";
import { editionAliases } from "./edition";

export default defineConfig({
  root: fileURLToPath(new URL("../", import.meta.url)),
  plugins: [react()],
  resolve: { alias: editionAliases },
  test: {
    globals: true,
    projects: [
      {
        extends: true,
        test: {
          name: "app",
          include: ["src/**/*.spec.{ts,tsx}"],
          environment: "jsdom",
          environmentOptions: { jsdom: { url: "http://localhost/" } },
          setupFiles: ["src/__mocks__/global.ts"],
        },
      },
      {
        extends: true,
        test: {
          name: "config",
          include: ["config/**/*.spec.ts"],
          environment: "node",
        },
      },
    ],
    pool: "forks",
    maxWorkers: 2,
    testTimeout: 20000,
    coverage: {
      provider: "v8",
      include: ["src/**/*.{ts,tsx}"],
      exclude: ["src/**/__tests__/**", "src/__mocks__/**"],
      reporter: ["text", "html", "cobertura"],
    },
  },
});
