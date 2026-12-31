function object(value: unknown): Record<string, unknown> {
  if (!value || typeof value !== 'object' || Array.isArray(value)) {
    throw new Error('Invalid catalogue metadata: expected an object');
  }
  return value as Record<string, unknown>;
}

function string(value: unknown): string {
  if (typeof value !== 'string' || !value.trim()) {
    throw new Error('Invalid catalogue metadata: expected a nonempty string');
  }
  return value;
}

function path(value: unknown): string {
  const result = string(value);
  if (/[\\:?#%]/.test(result) || result.split('/').some(part => !part || part === '.' || part === '..')) {
    throw new Error('Invalid catalogue file path');
  }
  return result;
}

function paths(value: unknown): string[] {
  if (!Array.isArray(value)) throw new Error('Invalid catalogue file list');
  const result = value.map(path);
  if (new Set(result).size !== result.length) throw new Error('Duplicate catalogue file');
  return result;
}

function parseDefaults(value: unknown) {
  const defaults = object(value);
  if (Object.keys(defaults).sort().join(',') !== 'cat,cfg,test') throw new Error('Invalid catalogue defaults');
  return { cat: path(defaults.cat), cfg: path(defaults.cfg), test: path(defaults.test) };
}

export function parseCatalogueIndex(value: unknown) {
  const index = object(value);
  if (!Array.isArray(index.catalogues) || !index.catalogues.length) throw new Error('No catalogues in the index');
  const catalogues = index.catalogues.map(value => {
    const entry = object(value);
    const id = string(entry.id);
    if (!/^[A-Za-z0-9][A-Za-z0-9_.-]*$/.test(id)) throw new Error('Invalid catalogue ID');
    const shelf = path(entry.shelf);
    if (shelf !== `catalogue/${id}/shelf.json`) throw new Error('Invalid catalogue shelf URL');
    return { id, label: string(entry.label), shelf, defaults: parseDefaults(entry.defaults) };
  });
  const ids = catalogues.map(entry => entry.id.toLowerCase());
  if (new Set(ids).size !== ids.length) throw new Error('Duplicate catalogue ID');
  const aliases = new Map<string, string>();
  for (const catalogue of catalogues) {
    for (const alias of [catalogue.id, catalogue.label]) {
      const key = alias.trim().toLowerCase();
      if (aliases.has(key) && aliases.get(key) !== catalogue.id) throw new Error('Ambiguous catalogue label');
      aliases.set(key, catalogue.id);
    }
  }
  const defaultCatalogue = string(index.defaultCatalogue);
  if (!catalogues.some(entry => entry.id === defaultCatalogue)) throw new Error('Default catalogue is not in the index');
  return { defaultCatalogue, catalogues };
}

export type CatalogueIndex = ReturnType<typeof parseCatalogueIndex>;

export function parseShelf(value: unknown, defaults: CatalogueIndex['catalogues'][number]['defaults']) {
  const shelf = object(value);
  const record = string(shelf.record);
  const cats = paths(shelf.cats);
  const cfgs = paths(shelf.cfgs);
  const illustrative_tests = paths(shelf.illustrative_tests);
  const bells = shelf.bells == null ? null : paths(shelf.bells);
  if (!cats.includes(defaults.cat) || !cfgs.includes(defaults.cfg) || !illustrative_tests.includes(defaults.test)) {
    throw new Error('Catalogue defaults must reference files in the shelf');
  }
  if (shelf.defaults !== undefined) {
    const declared = parseDefaults(shelf.defaults);
    if (declared.cat !== defaults.cat || declared.cfg !== defaults.cfg || declared.test !== defaults.test) {
      throw new Error('Catalogue index and shelf defaults disagree');
    }
  }
  const compatibilities = shelf.compatibilities == null ? null : (() => {
    if (!Array.isArray(shelf.compatibilities)) throw new Error('Invalid catalogue compatibilities');
    return shelf.compatibilities.map(value => {
      const entry = object(value);
      const compatible = { cats: paths(entry.cats ?? []), bells: paths(entry.bells ?? []), litmuses: paths(entry.litmuses ?? []) };
      if (compatible.cats.some(file => !cats.includes(file)) || compatible.bells.some(file => !bells?.includes(file)) || compatible.litmuses.some(file => !illustrative_tests.includes(file))) {
        throw new Error('Compatibility references a file outside the shelf');
      }
      return compatible;
    });
  })();
  return { record, cats, cfgs, illustrative_tests, bells, compatibilities, defaults };
}
