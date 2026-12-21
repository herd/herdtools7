import { mkdtempSync, mkdirSync, readFileSync, rmSync, unlinkSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { rolldownVersion, rollupVersion, version as viteVersion } from "vite";
import { expect, it, vi } from "vitest";
import config from "../vite.config";
import { validateRuntime } from "../validateRuntime";

const content = vi.hoisted(() => ({
  name: "",
  introduction: "",
  assets: { favicon: "" },
}));

vi.mock("../../src/editions/open/content", () => ({ content }));

const template = readFileSync(new URL("../../index.html", import.meta.url), "utf8");

it.each([
  ["Memory models", "Memory models"],
  ["Memory $& $$ $` $' $1 Model", "Memory $&amp; $$ $` $&#39; $1 Model"],
  [
    'Models & "quotes" <img src=x onerror="alert(1)">',
    "Models &amp; &quot;quotes&quot; &lt;img src=x onerror=&quot;alert(1)&quot;&gt;",
  ],
  ["</title><script>alert('site')</script>", "&lt;/title&gt;&lt;script&gt;alert(&#39;site&#39;)&lt;/script&gt;"],
  ["", ""],
])("preserves configured HTML metadata as literal text: %j", async (value, escaped) => {
  content.name = value;
  content.introduction = `About ${value}`;
  content.assets.favicon = `/icons/${value}.svg`;

  // Exercise the build's real hook without starting Vite or needing runtime assets.
  const plugin = config.plugins?.flat().find(
    (entry) => entry && typeof entry === "object" && "name" in entry && entry.name === "public-site",
  );
  if (
    !plugin || !("transformIndexHtml" in plugin) ||
    !plugin.transformIndexHtml || typeof plugin.transformIndexHtml !== "object"
  ) {
    throw new Error("Missing public-site HTML hook");
  }
  const handler = plugin.transformIndexHtml.handler;
  const html = await handler.call({
    debug: vi.fn(),
    info: vi.fn(),
    warn: vi.fn(),
    error: (error) => { throw new Error(typeof error === "string" ? error : error.message); },
    meta: { rolldownVersion, rollupVersion, viteVersion, watchMode: false },
  }, template, { path: "/index.html", filename: "index.html" });
  if (typeof html !== "string") throw new Error("Expected rendered HTML");

  // Explicit encoded fixtures catch replacement-token expansion and HTML injection.
  expect(html).toContain(`<title>${escaped}</title>`);
  expect(html).toContain(`<meta name="description" content="About ${escaped}" />`);
  expect(html).toContain(`<link rel="icon" href="/icons/${escaped}.svg" />`);
  expect(html.match(/<script\b/g)).toHaveLength(2);
  expect(html).not.toContain("<img");
});

it('validates generated catalogue metadata against the staged runtime files', () => {
  const runtime = mkdtempSync(join(tmpdir(), 'herd-runtime-'));
  const defaults = { cat: 'cats/model.cat', cfg: 'cfgs/web.cfg', test: 'tests/MP.litmus' };
  try {
    mkdirSync(join(runtime, 'weblib'));
    writeFileSync(join(runtime, 'weblib/model.cat'), 'library');
    mkdirSync(join(runtime, 'catalogue/x86/cats'), { recursive: true });
    mkdirSync(join(runtime, 'catalogue/x86/cfgs'), { recursive: true });
    mkdirSync(join(runtime, 'catalogue/x86/tests'), { recursive: true });
    writeFileSync(join(runtime, 'jerd.js'), 'runtime');
    writeFileSync(join(runtime, 'catalogue/index.json'), JSON.stringify({
      defaultCatalogue: 'x86',
      catalogues: [{ id: 'x86', label: 'X86', shelf: 'catalogue/x86/shelf.json', defaults }],
    }));
    writeFileSync(join(runtime, 'catalogue/x86/shelf.json'), JSON.stringify({
      record: 'X86',
      cats: [defaults.cat],
      cfgs: [defaults.cfg],
      illustrative_tests: [defaults.test],
      bells: null,
      defaults,
    }));
    for (const file of Object.values(defaults)) writeFileSync(join(runtime, 'catalogue/x86', file), 'asset');
    writeFileSync(join(runtime, 'catalogue/x86', defaults.cfg), ''); // Empty configurations are valid.

    expect(() => validateRuntime(runtime)).not.toThrow();

    writeFileSync(join(runtime, 'jerd.js'), '');
    expect(() => validateRuntime(runtime)).toThrow('Missing or empty Herdtools runtime: jerd.js');
    writeFileSync(join(runtime, 'jerd.js'), 'runtime');
    unlinkSync(join(runtime, 'weblib/model.cat'));
    expect(() => validateRuntime(runtime)).toThrow('Missing or empty Herdtools runtime: weblib');
    writeFileSync(join(runtime, 'weblib/model.cat'), 'library');

    for (const file of Object.values(defaults)) {
      const asset = join(runtime, 'catalogue/x86', file);
      const bytes = readFileSync(asset);
      unlinkSync(asset);
      expect(() => validateRuntime(runtime)).toThrow('Missing catalogue file');
      writeFileSync(asset, bytes);
    }

    const indexPath = join(runtime, 'catalogue/index.json');
    const originalIndex = readFileSync(indexPath, 'utf8');
    for (const malformed of [
      'not JSON',
      originalIndex.replace('"defaultCatalogue":"x86"', '"defaultCatalogue":"missing"'),
      originalIndex.replace(defaults.cat, 'cats/missing.cat'),
    ]) {
      writeFileSync(indexPath, malformed);
      expect(() => validateRuntime(runtime)).toThrow();
      expect(readFileSync(indexPath, 'utf8')).toBe(malformed);
    }
    unlinkSync(indexPath);
    expect(() => validateRuntime(runtime)).toThrow('Missing Herdtools runtime asset: catalogue/index.json');
  } finally {
    rmSync(runtime, { recursive: true, force: true });
  }
});
