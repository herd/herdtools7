/**
 * Wraps window.localStorage functionality to handle QuotaExceeded errors
 */

export class LocalStorage {
  static quotaExceededHandlers: (() => void)[] = [];

  static setItem(key: string, value: string) {
    try {
      window.localStorage.setItem(key, value);
    }
    catch (err) {
      if (err instanceof DOMException && (err.name === "QuotaExceededError" || err.name === "NS_ERROR_DOM_QUOTA_REACHED")) {
        LocalStorage.quotaExceededHandlers.map((handler) => handler());
      }
      else {
        throw err;
      }
    }
  }

  static getItem(key: string): string | null {
    return window.localStorage.getItem(key);
  }

  static onQuotaExceeded(handler: () => void) {
    LocalStorage.quotaExceededHandlers.push(handler);
  }
}
