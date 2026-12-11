import { describe, expect, it } from 'vitest';

import { getCookieValue } from '../cookie';

describe('utils/cookie', () => {

  it('getCookieValue()', () => {
    document.cookie = 'foo=bar;'
    expect(getCookieValue('invalid')).toStrictEqual(null);
    expect(getCookieValue('foo')).toStrictEqual('bar');
    document.cookie = 'foo=; Max-Age=0';
  });
});
