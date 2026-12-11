import { fileURLToPath } from "node:url";

const source = (path: string) =>
  fileURLToPath(new URL(`../src/${path}`, import.meta.url));

// The standalone application always resolves its own public implementations.
export const editionAliases = [
  { find: "@herd/ui/styles", replacement: source("ui/open/styles.scss") },
  { find: "@herd/ui", replacement: source("ui/open/index.tsx") },
  { find: "@herd/site", replacement: source("editions/open/index.tsx") },
];
