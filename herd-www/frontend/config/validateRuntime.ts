import { existsSync, readFileSync, readdirSync, statSync } from "node:fs";
import { join } from "node:path";
import { parseCatalogueIndex, parseShelf } from "../src/utils/catalogue";

export function validateRuntime(publicDir: string) {
  for (const asset of ["jerd.js", "catalogue/index.json", "weblib"]) {
    if (!existsSync(join(publicDir, asset))) {
      throw new Error(`Missing Herdtools runtime asset: ${asset}. Stage a generated runtime as described in README.md.`);
    }
  }
  const program = statSync(join(publicDir, "jerd.js"));
  if (!program.isFile() || program.size === 0) throw new Error("Missing or empty Herdtools runtime: jerd.js");
  const library = join(publicDir, "weblib");
  if (!statSync(library).isDirectory() ||
      !readdirSync(library, { recursive: true, encoding: "utf8" }).some(file => statSync(join(library, file)).isFile())) {
    throw new Error("Missing or empty Herdtools runtime: weblib");
  }
  const index = parseCatalogueIndex(JSON.parse(readFileSync(join(publicDir, "catalogue/index.json"), "utf8")));
  for (const catalogue of index.catalogues) {
    const shelf = parseShelf(JSON.parse(readFileSync(join(publicDir, catalogue.shelf), "utf8")), catalogue.defaults);
    for (const file of [...shelf.cats, ...shelf.cfgs, ...shelf.illustrative_tests, ...(shelf.bells ?? [])]) {
      const asset = join(publicDir, "catalogue", catalogue.id, file);
      if (!existsSync(asset) || !statSync(asset).isFile()) throw new Error(`Missing catalogue file: ${asset}`);
    }
  }
}
