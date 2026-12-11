import { describe, expect, it } from 'vitest';

import {
  toUiTheme,
  toAppTheme,
  toMonacoTheme,
} from '../theme';

describe('theme conversions', () => {
  it('normalizes document theme values', () => {
    expect(toAppTheme('light')).toBe('light');
    expect(toAppTheme('dark')).toBe('dark');
    expect(toAppTheme(null)).toBe('dark');
  });

  it('maps application themes to component themes', () => {
    expect(toUiTheme('light')).toBe('default');
    expect(toUiTheme('dark')).toBe('dark');
    expect(toMonacoTheme('light')).toBe('light');
    expect(toMonacoTheme('dark')).toBe('vs-dark');
  });
});
