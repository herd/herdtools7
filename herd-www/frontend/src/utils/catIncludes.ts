function trimSlashes(value: string): string {
  return value.replace(/^\/+|\/+$/g, '');
}

export function getCatIncludeBase(fileName: string): string {
  const parts = trimSlashes(fileName).split('/').filter(Boolean);

  if (parts[0] === 'cats' || parts[0] === 'weblib') {
    parts.shift();
  }

  if (parts.length <= 1) {
    return '';
  }

  parts.pop();
  return `${parts.join('/')}/`;
}

export function resolveWeblibInclude(
  selectedFile: string,
  includeFile: string,
): string {
  const normalizedInclude = trimSlashes(includeFile);

  if (normalizedInclude.includes('/')) {
    return normalizedInclude;
  }

  return `${getCatIncludeBase(selectedFile)}${normalizedInclude}`;
}
