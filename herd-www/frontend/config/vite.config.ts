import react from "@vitejs/plugin-react";
import { fileURLToPath } from "node:url";
import { defineConfig, type Plugin } from "vite";
import { content } from "../src/editions/open/content";
import { editionAliases } from "./edition";
import { validateRuntime } from "./validateRuntime";

const root = fileURLToPath(new URL("../", import.meta.url));

function escapeHtml(value: string) {
  return value.replace(
    /[&<>"']/g,
    (character) =>
      ({ "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;", "'": "&#39;" })[character]!,
  );
}

function publicSite(): Plugin {
  return {
    name: "public-site",
    buildStart() {
      validateRuntime(`${root}public`);
    },
    transformIndexHtml: {
      order: "pre",
      handler: (html) =>
        html
          .replace("{{siteName}}", () => escapeHtml(content.name))
          .replace("{{description}}", () => escapeHtml(content.introduction))
          .replace("{{favicon}}", () => escapeHtml(content.assets.favicon)),
    },
  };
}

export default defineConfig({
  root,
  envDir: root,
  base: "./",
  publicDir: `${root}public`,
  resolve: {
    alias: [
      // Replace Monaco's vendored DOMPurify with the patched npm dependency.
      { find: /^\.\/dompurify\/dompurify\.js$/, replacement: fileURLToPath(import.meta.resolve("dompurify")) },
      ...editionAliases,
    ],
    dedupe: ["react", "react-dom"],
  },
  plugins: [react(), publicSite()],
  build: { outDir: `${root}dist`, sourcemap: true },
});
