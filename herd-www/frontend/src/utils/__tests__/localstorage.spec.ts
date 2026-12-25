import { afterEach, describe, expect, it, vi } from 'vitest';

import { LocalStorage } from '../localstorage';


describe('utils/files', () => {
  afterEach(() => {vi.restoreAllMocks();});

  it("accepts new error handlers", () => {
    LocalStorage.onQuotaExceeded(() => {});

    expect(LocalStorage.quotaExceededHandlers.length).toBeGreaterThan(0);
  });

  it("calls handlers on error", () => {
    const callback = vi.fn(() => {});

    LocalStorage.onQuotaExceeded(callback);

    vi.spyOn(Storage.prototype, 'setItem').mockImplementation((key: string, value: string) => {
      throw new DOMException(key+value, "QuotaExceededError");
    });

    LocalStorage.setItem("test", "value");
    expect(callback).toHaveBeenCalled();
  });
});
