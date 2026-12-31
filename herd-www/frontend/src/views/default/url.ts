export type RecordOption = {
  text: string;
  value: string;
};

export type ParsedUrlSelection = {
  hasQuery: boolean;
  record?: string;
  cats: string[];
  litmuses: string[];
};

const RECORD_QUERY_PARAM = 'catalogue_directory';
const LEGACY_RECORD_QUERY_PARAM = 'record';
const CAT_QUERY_PARAM = 'cat';
const TEST_QUERY_PARAM = 'test';
const MANAGED_QUERY_PARAMS = new Set([
  RECORD_QUERY_PARAM,
  LEGACY_RECORD_QUERY_PARAM,
  CAT_QUERY_PARAM,
  TEST_QUERY_PARAM,
]);

function normalize(value: string): string {
  return value.trim().toLowerCase();
}

function readRawQueryParams(search: string, key: string): string[] | undefined {
  const query = search.startsWith('?') ? search.slice(1) : search;
  const values: string[] = [];

  try {
    for (const segment of query.split('&')) {
      if (segment === '') {
        continue;
      }

      const separatorIndex = segment.indexOf('=');
      const rawKey =
        separatorIndex >= 0 ? segment.slice(0, separatorIndex) : segment;
      const rawValue =
        separatorIndex >= 0 ? segment.slice(separatorIndex + 1) : '';

      if (decodeURIComponent(rawKey) === key) {
        const value = decodeURIComponent(rawValue).trim();
        if (value !== '') {
          values.push(value);
        }
      }
    }
  } catch (error) {
    if (error instanceof URIError) {
      return undefined;
    }

    throw error;
  }

  return values;
}

function getFileAliases(fileName: string): string[] {
  const baseName = fileName.split('/').pop() ?? fileName;
  const stem = baseName.replace(/\.[^.]+$/, '');
  const pathStem = fileName.replace(/\.[^.]+$/, '');
  const pathWithoutRoot = pathStem.split('/').slice(1).join('/');

  return [fileName, pathStem, pathWithoutRoot, baseName, stem]
    .filter(Boolean)
    .map(normalize);
}

export function parseUrlSelection(search: string): ParsedUrlSelection {
  const params = new URLSearchParams(search);
  const readParam = (key: string): string | undefined => {
    const value = params.get(key)?.trim();
    return value ? value : undefined;
  };
  const readParams = (key: string): string[] => {
    const rawValues = readRawQueryParams(search, key);
    if (rawValues !== undefined) {
      return rawValues;
    }

    return params.getAll(key).map((value) => value.trim()).filter(Boolean);
  };

  return {
    hasQuery: [...params.keys()].length > 0,
    record:
      readParam(RECORD_QUERY_PARAM) ?? readParam(LEGACY_RECORD_QUERY_PARAM),
    cats: readParams(CAT_QUERY_PARAM),
    litmuses: readParams(TEST_QUERY_PARAM),
  };
}

export function resolveRecordSelection(
  requestedRecord: string | undefined,
  records: RecordOption[],
): string | undefined {
  if (requestedRecord === undefined) {
    return undefined;
  }

  const normalizedRequest = normalize(requestedRecord);
  return records.find((record) => {
    return (
      normalize(record.value) === normalizedRequest ||
      normalize(record.text) === normalizedRequest
    );
  })?.value;
}

export function resolveFileSelection(
  requestedFile: string | undefined,
  fileOptions: string[],
): string | undefined {
  if (requestedFile === undefined) {
    return undefined;
  }

  const normalizedRequest = normalize(requestedFile);
  const alternateRequest = normalizedRequest.replace(/\s+/g, '+');

  return fileOptions.find((fileName) => {
    const aliases = getFileAliases(fileName);
    return (
      aliases.includes(normalizedRequest) || aliases.includes(alternateRequest)
    );
  });
}

export function resolveFileSelections(
  requestedFiles: string[],
  fileOptions: string[],
): { matched: string[]; unmatched: string[] } {
  const matched: string[] = [];
  const unmatched: string[] = [];

  for (const requestedFile of requestedFiles) {
    const resolvedFile = resolveFileSelection(requestedFile, fileOptions);

    if (resolvedFile === undefined) {
      unmatched.push(requestedFile);
      continue;
    }

    if (!matched.includes(resolvedFile)) {
      matched.push(resolvedFile);
    }
  }

  return { matched, unmatched };
}

export function formatRecordSelection(
  recordValue: string,
  records: RecordOption[],
): string {
  return records.find((record) => record.value === recordValue)?.text ?? recordValue;
}

export function formatFileSelection(fileName: string): string {
  const parts = fileName.split('/');
  const fileNameWithoutExtension = parts.pop()?.replace(/\.[^.]+$/, '') ?? '';
  const root = parts[0];

  if (parts.length === 0) {
    return fileNameWithoutExtension;
  }

  if (root === 'cats' || root === 'tests' || root === 'weblib') {
    if (parts.length === 1) {
      return fileNameWithoutExtension;
    }

    return [...parts.slice(1), fileNameWithoutExtension].join('/');
  }

  return [...parts, fileNameWithoutExtension].join('/');
}

export function buildSelectionUrl({
  pathname,
  search = '',
  hash = '',
  records,
  record,
  cats,
  litmuses,
}: {
  pathname: string;
  search?: string;
  hash?: string;
  records: RecordOption[];
  record: string;
  cats: string[];
  litmuses: string[];
}): string {
  const currentParams = new URLSearchParams(search);
  const params = new URLSearchParams();

  for (const [key, value] of currentParams.entries()) {
    if (!MANAGED_QUERY_PARAMS.has(key)) {
      params.append(key, value);
    }
  }

  params.set(RECORD_QUERY_PARAM, formatRecordSelection(record, records));

  if (cats.length > 0) {
    for (const cat of cats) {
      params.append(CAT_QUERY_PARAM, formatFileSelection(cat));
    }
  } else {
    params.append(CAT_QUERY_PARAM, '');
  }

  if (litmuses.length > 0) {
    for (const litmus of litmuses) {
      params.append(TEST_QUERY_PARAM, formatFileSelection(litmus));
    }
  } else {
    params.append(TEST_QUERY_PARAM, '');
  }

  const query = params.toString();
  return `${pathname}${query ? `?${query}` : ''}${hash}`;
}
