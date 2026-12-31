import { describe, expect, it } from 'vitest';

import getConfig from '../config';

/**
 * See src/@mocks/global.ts
 */
describe('utils/config', () => {

  it('getConfig()', () => {
    expect(getConfig('foo')).toStrictEqual('bar');
  });
});
