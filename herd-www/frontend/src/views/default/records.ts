import { fetch_json } from '../../services/herd';
import { CatalogueIndex, parseCatalogueIndex } from '../../utils/catalogue';

export { parseCatalogueIndex, parseShelf } from '../../utils/catalogue';
export type { CatalogueIndex } from '../../utils/catalogue';

export async function loadCatalogueIndex(): Promise<CatalogueIndex> {
  return parseCatalogueIndex(await fetch_json<unknown>('catalogue/index.json'));
}
