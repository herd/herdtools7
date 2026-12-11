import { describe, expect, it } from 'vitest';

import { upload } from '../files';

describe('utils/files', () => {

  it('uploads files correctly', async () => {
    const test_str = 'this is a test string'
    const blob = new Blob([test_str]);
    const file = new File([blob], 'test.txt')
    upload(file).then(
      (result) => {
        expect(result).toEqual(test_str)
      }
    )
  });
});
