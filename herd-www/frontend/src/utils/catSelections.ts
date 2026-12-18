import { resolveFileSelection } from '../views/default/url';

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
