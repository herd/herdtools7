import { describe, expect, it } from 'vitest';

import {
  normalizeWeblibCatSelection,
  resolveCatSelections,
} from '../catSelections';

describe('cat selection helpers', () => {
  it('normalizes unmatched URL cats to weblib cat files', () => {
    expect(normalizeWeblibCatSelection('ArmARM-M.b/aarch64hwreqs')).toBe(
      'ArmARM-M.b/aarch64hwreqs.cat',
    );
    expect(normalizeWeblibCatSelection('weblib/ArmARM-M.b/aarch64hwreqs.cat')).toBe(
      'ArmARM-M.b/aarch64hwreqs.cat',
    );
  });

  it('rejects unsupported weblib fallback paths', () => {
    expect(normalizeWeblibCatSelection('')).toBeUndefined();
    expect(normalizeWeblibCatSelection('cats/ArmARM-M.b/aarch64')).toBeUndefined();
    expect(normalizeWeblibCatSelection('tests/MP')).toBeUndefined();
    expect(normalizeWeblibCatSelection('../aarch64hwreqs')).toBeUndefined();
  });

  it('resolves catalogue cats first and falls back to weblib cats', () => {
    expect(
      resolveCatSelections(
        [
          'ArmARM-M.b/aarch64',
          'ArmARM-M.b/aarch64hwreqs',
          'ArmARM-M.b/aarch64',
        ],
        ['cats/ArmARM-M.b/aarch64.cat'],
      ),
    ).toEqual([
      'cats/ArmARM-M.b/aarch64.cat',
      'ArmARM-M.b/aarch64hwreqs.cat',
    ]);
  });
});
