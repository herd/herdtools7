import { cleanup } from '@testing-library/react';
import { afterEach, beforeEach, vi } from 'vitest';
import { CatLinkProvider } from '../utils/cat.language';

// Monaco requires a browser; keep its include-link provider available to editor tests.
vi.mock('../utils/loadMonaco', () => ({ cat: new CatLinkProvider() }));

beforeEach(() => {
  vi.stubGlobal('__INITIAL_STATE__', { foo: 'bar' });
});

afterEach(() => {
  // Unmount before resetting globals used by component cleanup callbacks.
  cleanup();
  vi.restoreAllMocks();
  vi.resetAllMocks();
  vi.unstubAllGlobals();
  vi.useRealTimers();
  localStorage.clear();
  sessionStorage.clear();
  document.documentElement.removeAttribute('theme');
  document.cookie = 'themeToken=; Max-Age=0; path=/';
});
