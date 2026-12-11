import { expect, it, vi } from 'vitest';

const herdMocks = vi.hoisted(() => ({ fetch_json: vi.fn() }));

vi.mock('../../../services/herd', () => herdMocks);

const defaults = {
  cat: 'cats/default.cat',
  cfg: 'cfgs/web.cfg',
  test: 'tests/MP.litmus',
};

it('parses catalogue IDs and labels supplied by the built runtime', async () => {
  const { parseCatalogueIndex } = await import('../records');

  expect(parseCatalogueIndex({
    defaultCatalogue: 'x86-only',
    catalogues: [{
      id: 'x86-only',
      label: 'Custom X86 catalogue',
      shelf: 'catalogue/x86-only/shelf.json',
      defaults,
    }],
  })).toEqual({
    defaultCatalogue: 'x86-only',
    catalogues: [{
      id: 'x86-only',
      label: 'Custom X86 catalogue',
      shelf: 'catalogue/x86-only/shelf.json',
      defaults,
    }],
  });
});

it('rejects invalid catalogue defaults and default catalogue references', async () => {
  const { parseCatalogueIndex } = await import('../records');
  const index = {
    defaultCatalogue: 'x86',
    catalogues: [{ id: 'x86', label: 'X86', shelf: 'catalogue/x86/shelf.json', defaults }],
  };

  expect(() => parseCatalogueIndex({ ...index, defaultCatalogue: 'missing' }))
    .toThrow('Default catalogue is not in the index');
  expect(() => parseCatalogueIndex({
    ...index,
    catalogues: [{ ...index.catalogues[0], defaults: { cat: defaults.cat, cfg: defaults.cfg } }],
  })).toThrow('Invalid catalogue defaults');
  expect(() => parseCatalogueIndex({
    ...index,
    catalogues: [
      index.catalogues[0],
      { id: 'x86-alt', label: ' x86 ', shelf: 'catalogue/x86-alt/shelf.json', defaults },
    ],
  })).toThrow('Ambiguous catalogue label');
});

it('uses manifest defaults even when shelves list other files first', async () => {
  const { parseShelf } = await import('../records');
  const shelfDefaults = {
    cat: 'cats/selected.cat',
    cfg: 'cfgs/selected.cfg',
    test: 'tests/selected.litmus',
  };

  expect(parseShelf({
    record: 'X86',
    cats: ['cats/first.cat', shelfDefaults.cat],
    cfgs: ['cfgs/first.cfg', shelfDefaults.cfg],
    illustrative_tests: ['tests/first.litmus', shelfDefaults.test],
    bells: null,
    defaults: shelfDefaults,
  }, shelfDefaults).defaults).toEqual(shelfDefaults);
});

it('rejects shelves whose declared or compatible files disagree with the manifest', async () => {
  const { parseShelf } = await import('../records');
  const shelf = {
    record: 'X86',
    cats: [defaults.cat],
    cfgs: [defaults.cfg],
    illustrative_tests: [defaults.test],
    bells: null,
  };

  expect(() => parseShelf({ ...shelf, defaults: { ...defaults, cat: 'cats/other.cat' } }, defaults))
    .toThrow('Catalogue index and shelf defaults disagree');
  expect(() => parseShelf({ ...shelf, compatibilities: [{ cats: ['cats/other.cat'] }] }, defaults))
    .toThrow('Compatibility references a file outside the shelf');
});

it('loads and validates the generated catalogue index', async () => {
  herdMocks.fetch_json.mockResolvedValue({
    defaultCatalogue: 'x86',
    catalogues: [{ id: 'x86', label: 'X86', shelf: 'catalogue/x86/shelf.json', defaults }],
  });
  const { loadCatalogueIndex } = await import('../records');

  await expect(loadCatalogueIndex()).resolves.toMatchObject({ defaultCatalogue: 'x86' });
  expect(herdMocks.fetch_json).toHaveBeenCalledWith('catalogue/index.json');
});
