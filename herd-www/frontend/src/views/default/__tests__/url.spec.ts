import { describe, expect, it } from 'vitest';

import {
  buildSelectionUrl,
  formatFileSelection,
  parseUrlSelection,
  resolveFileSelection,
  resolveFileSelections,
  resolveRecordSelection,
} from '../url';

const records = [
  { text: 'AArch64', value: 'aarch64' },
  { text: 'AArch64 MTE', value: 'aarch64-MTE' },
  { text: 'X86', value: 'x86' },
];

describe('default URL helpers', () => {
  it('parses catalogue_directory, cat, and repeated test values from the query string', () => {
    expect(
      parseUrlSelection(
        '?catalogue_directory=AArch64+MTE&cat=aarch64-MTE&test=Wt%2BRtWtRt&test=coWR-mte',
      ),
    ).toEqual({
      hasQuery: true,
      record: 'AArch64 MTE',
      cats: ['aarch64-MTE'],
      litmuses: ['Wt+RtWtRt', 'coWR-mte'],
    });
  });

  it('preserves literal plus signs in cat and test query params', () => {
    expect(
      parseUrlSelection(
        '?catalogue_directory=AArch64&cat=aarch64-v04&test=2+2W+dmb.sy+po.litmus',
      ),
    ).toEqual({
      hasQuery: true,
      record: 'AArch64',
      cats: ['aarch64-v04'],
      litmuses: ['2+2W+dmb.sy+po.litmus'],
    });
  });

  it('accepts the legacy record query param', () => {
    expect(parseUrlSelection('?record=AArch64&cat=sc&test=MP')).toEqual({
      hasQuery: true,
      record: 'AArch64',
      cats: ['sc'],
      litmuses: ['MP'],
    });
  });

  it('matches records by key or display label', () => {
    expect(resolveRecordSelection('aarch64-MTE', records)).toBe('aarch64-MTE');
    expect(resolveRecordSelection('AArch64 MTE', records)).toBe('aarch64-MTE');
  });

  it('matches files by path, filename, stem, or plus-delimited stem', () => {
    const files = [
      'cats/aarch64-MTE.cat',
      'cats/ArmARM-M.a/aarch64.cat',
      'tests/Wt+RtWtRt.litmus',
      'tests/coWR-mte.litmus',
    ];

    expect(resolveFileSelection('aarch64-MTE', files)).toBe('cats/aarch64-MTE.cat');
    expect(resolveFileSelection('ArmARM-M.a/aarch64', files)).toBe('cats/ArmARM-M.a/aarch64.cat');
    expect(resolveFileSelection('cats/ArmARM-M.a/aarch64', files)).toBe('cats/ArmARM-M.a/aarch64.cat');
    expect(resolveFileSelection('Wt+RtWtRt', files)).toBe('tests/Wt+RtWtRt.litmus');
    expect(resolveFileSelection('Wt RtWtRt', files)).toBe('tests/Wt+RtWtRt.litmus');
  });

  it('resolves multiple files and reports unmatched values', () => {
    expect(
      resolveFileSelections(['Wt+RtWtRt', 'missing', 'coWR-mte'], [
        'tests/Wt+RtWtRt.litmus',
        'tests/coWR-mte.litmus',
      ]),
    ).toEqual({
      matched: ['tests/Wt+RtWtRt.litmus', 'tests/coWR-mte.litmus'],
      unmatched: ['missing'],
    });
  });

  it('builds shareable URLs from the current record and open files', () => {
    expect(
      buildSelectionUrl({
        pathname: '/architectures/tools/herd7/',
        records,
        record: 'aarch64-MTE',
        cats: ['cats/aarch64-MTE.cat'],
        litmuses: ['tests/Wt+RtWtRt.litmus', 'tests/coWR-mte.litmus'],
      }),
    ).toBe('/architectures/tools/herd7/?catalogue_directory=AArch64+MTE&cat=aarch64-MTE&test=Wt%2BRtWtRt&test=coWR-mte');

    expect(formatFileSelection('tests/Wt+RtWtRt.litmus')).toBe('Wt+RtWtRt');
    expect(formatFileSelection('cats/ArmARM-M.a/aarch64.cat')).toBe('ArmARM-M.a/aarch64');
    expect(formatFileSelection('ArmARM-M.b/aarch64hwreqs.cat')).toBe('ArmARM-M.b/aarch64hwreqs');
    expect(formatFileSelection('weblib/ArmARM-M.b/aarch64hwreqs.cat')).toBe('ArmARM-M.b/aarch64hwreqs');
  });

  it('preserves unrelated query params while replacing managed selection params', () => {
    expect(
      buildSelectionUrl({
        pathname: '/architectures/tools/herd7/',
        search: '?view=compact&catalogue_directory=X86&cat=tso&test=SB&record=legacy',
        records,
        record: 'aarch64',
        cats: ['cats/aarch64.cat'],
        litmuses: ['tests/MP.litmus'],
      }),
    ).toBe('/architectures/tools/herd7/?view=compact&catalogue_directory=AArch64&cat=aarch64&test=MP');
  });
});
