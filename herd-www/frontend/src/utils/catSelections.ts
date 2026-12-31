import { resolveFileSelection } from '../views/default/url';

export function getVisibleCatOptions<T extends { value: string }>(options: T[]): T[] {
  const paths = new Set(options.map((option) => option.value));
  const latestByModel = new Map<string, string>();

  for (const { value } of options) {
    const match = /^(.*\/)ArmARM-[A-Z]\.[a-z]\/([^/]+\.cat)$/.exec(value);
    if (!match) continue;
    const canonicalPath = `${match[1]}${match[2]}`;
    if (!paths.has(canonicalPath)) continue;
    const previous = latestByModel.get(canonicalPath);
    if (!previous || value > previous) latestByModel.set(canonicalPath, value);
  }

  const latestAliases = new Set(latestByModel.values());

  return options.filter((option) =>
    !latestAliases.has(option.value) && !/-v\d{2}\.cat$/.test(option.value),
  );
}

export function normalizeWeblibCatSelection(
  requestedFile: string,
): string | undefined {
  let fileName = requestedFile.trim().replace(/^\/+/, '');

  if (fileName.startsWith('weblib/')) {
    fileName = fileName.slice('weblib/'.length);
  }

  if (
    fileName === '' ||
    fileName.startsWith('cats/') ||
    fileName.startsWith('tests/') ||
    fileName.includes('..')
  ) {
    return undefined;
  }

  const baseName = fileName.split('/').pop() ?? '';
  if (baseName === '') {
    return undefined;
  }

  return /\.[^/.]+$/.test(baseName) ? fileName : `${fileName}.cat`;
}

export function resolveCatSelections(
  requestedFiles: string[],
  catOptions: string[],
): string[] {
  const resolvedFiles: string[] = [];

  for (const requestedFile of requestedFiles) {
    const resolvedFile =
      resolveFileSelection(requestedFile, catOptions) ??
      normalizeWeblibCatSelection(requestedFile);

    if (resolvedFile !== undefined && !resolvedFiles.includes(resolvedFile)) {
      resolvedFiles.push(resolvedFile);
    }
  }

  return resolvedFiles;
}
