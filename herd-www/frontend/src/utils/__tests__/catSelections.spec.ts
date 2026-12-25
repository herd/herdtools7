import { describe, expect, it } from 'vitest';

import {
  getVisibleCatOptions,
  normalizeWeblibCatSelection,
  resolveCatSelections,
} from '../catSelections';

describe('cat selection helpers', () => {
  it('hides the latest release alias and legacy models while retaining earlier releases', () => {
    const options = [
      'cats/aarch64.cat',
      'cats/aarch64-v08.cat',
      'cats/aarch64-v00.cat',
      'cats/ArmARM-N.a/aarch64.cat',
      'cats/ArmARM-L.b/aarch64.cat',
      'cats/ArmARM-M.d/aarch64.cat',
      'cats/sc.cat',
      'cats/aarch64-MTE.cat',
    ].map((value) => ({ text: value, value }));

    expect(getVisibleCatOptions(options)).toEqual([
      options[0], options[4], options[5], options[6], options[7],
    ]);
  });

  it('updates the hidden release when a newer release is added', () => {
    const options = [
      'cats/ArmARM-N.b/aarch64.cat',
      'cats/aarch64.cat',
      'cats/ArmARM-N.a/aarch64.cat',
    ].map((value) => ({ value }));

    expect(getVisibleCatOptions(options)).toEqual([options[1], options[2]]);
  });

  it('retains versioned models when the unversioned model is absent', () => {
    const options = [
      { value: 'cats/ArmARM-N.a/aarch64.cat' },
      { value: 'cats/sc.cat' },
    ];

    expect(getVisibleCatOptions(options)).toEqual(options);
  });

  it('matches renamed models independently by filename and directory', () => {
    const options = [
      'models/renamed.cat',
      'models/ArmARM-N.a/renamed.cat',
      'models/ArmARM-M.d/renamed.cat',
      'models/other.cat',
      'models/ArmARM-M.d/other.cat',
      'models/ArmARM-N.a/unmatched.cat',
      'elsewhere/ArmARM-N.a/renamed.cat',
    ].map((value) => ({ text: value, value }));

    expect(getVisibleCatOptions(options)).toEqual([
      options[0], options[2], options[3], options[5], options[6],
    ]);
  });

  it('hides legacy snapshot filenames for any model and directory', () => {
    const options = [
      'renamed-v00.cat',
      'models/renamed-v08.cat',
      'other/nested/model-v10.cat',
      'models/model-v99.cat',
    ].map((value) => ({ value }));

    expect(getVisibleCatOptions(options)).toEqual([]);
  });

  it('preserves architecture versions, named variants, and version-like directory names', () => {
    const options = [
      'cats/arm-with-v8.cat',
      'cats/arm-common-v8.cat',
      'cats/arm-with-sc-v8-bis.cat',
      'cats/model-variant.cat',
      'cats/model-v08-experimental.cat',
      'models-v08/model.cat',
      'cats/ArmARM-M.d/model.cat',
    ].map((value) => ({ value }));

    expect(getVisibleCatOptions(options)).toEqual(options);
  });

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
