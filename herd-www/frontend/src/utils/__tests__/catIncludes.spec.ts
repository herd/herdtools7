import { describe, expect, it } from 'vitest';

import { getCatIncludeBase, resolveWeblibInclude } from '../catIncludes';

describe('cat include helpers', () => {
  it('returns an empty include base for root catalogue cats', () => {
    expect(getCatIncludeBase('cats/aarch64-v08.cat')).toBe('');
    expect(resolveWeblibInclude('cats/aarch64-v08.cat', 'aarch64hwreqs.cat')).toBe('aarch64hwreqs.cat');
  });

  it('returns the nested weblib include base for nested catalogue cats', () => {
    expect(getCatIncludeBase('cats/ArmARM-M.a/aarch64.cat')).toBe('ArmARM-M.a/');
    expect(resolveWeblibInclude('cats/ArmARM-M.a/aarch64.cat', 'aarch64hwreqs.cat')).toBe('ArmARM-M.a/aarch64hwreqs.cat');
  });

  it('returns the nested include base for already-open weblib cats', () => {
    expect(getCatIncludeBase('ArmARM-M.a/aarch64hwreqs.cat')).toBe('ArmARM-M.a/');
    expect(resolveWeblibInclude('ArmARM-M.a/aarch64hwreqs.cat', 'aarch64deps.cat')).toBe('ArmARM-M.a/aarch64deps.cat');
  });

  it('does not prefix explicit weblib-relative include paths', () => {
    expect(resolveWeblibInclude('cats/ArmARM-M.a/aarch64.cat', 'ArmARM-L.b/aarch64hwreqs.cat')).toBe('ArmARM-L.b/aarch64hwreqs.cat');
  });
});
