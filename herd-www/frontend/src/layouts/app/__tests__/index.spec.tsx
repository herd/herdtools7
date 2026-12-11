import { act, render, waitFor } from '@testing-library/react';
import type { ReactNode } from 'react';
import { beforeEach, describe, expect, it, vi } from 'vitest';

const monacoMocks = vi.hoisted(() => {
  const setTheme = vi.fn();
  const renderVisibleEditor = vi.fn();
  const renderHiddenEditor = vi.fn();
  const getEditors = vi.fn(() => [
    {
      getDomNode: () => ({
        getClientRects: () => [{}],
        isConnected: true,
      }),
      render: renderVisibleEditor,
    },
    {
      getDomNode: () => ({
        getClientRects: () => [],
        isConnected: true,
      }),
      render: renderHiddenEditor,
    },
  ]);
  return {
    getEditors,
    instance: { editor: { getEditors, setTheme } } as
      | { editor: { getEditors: typeof getEditors; setTheme: typeof setTheme } }
      | null,
    renderHiddenEditor,
    renderVisibleEditor,
    setTheme,
  };
});

vi.mock('@monaco-editor/react', () => ({
  useMonaco: () => monacoMocks.instance
}));
vi.mock('@herd/site', () => ({
  Navigation: () => null,
  Header: () => null,
  Footer: () => <div data-testid="footer" />,
  Disclaimer: () => <p>Simulator disclaimer</p>,
  edition: 'open',
}));
vi.mock('../../../providers/history', () => ({
  HistoryProvider: ({ children }: { children?: ReactNode }) => <>{children}</>
}));
vi.mock('../../../providers/interface', () => ({
  InterfaceProvider: ({ children }: { children?: ReactNode }) => <>{children}</>
}));
vi.mock('../../../views/default', () => ({
  default: () => <div data-testid="default-view" />
}));

import App from '..';

describe('App theme', () => {

  beforeEach(() => {
    document.documentElement.removeAttribute('theme');
    monacoMocks.instance = {
      editor: {
        getEditors: monacoMocks.getEditors,
        setTheme: monacoMocks.setTheme,
      },
    };
    vi.clearAllMocks();
  });

  it('uses the initial document theme', () => {
    document.documentElement.setAttribute('theme', 'light');

    const component = render(<App />);

    expect(component.container.querySelector('.herd-app')?.getAttribute('data-theme')).toBe('light');
  });

  it('renders the disclaimer without a separate about section', () => {
    const component = render(<App />);

    expect(component.getByLabelText('License disclaimer').textContent).toBe('Simulator disclaimer');
    expect(component.queryByText('About the simulator')).toBeNull();
  });

  it('propagates live document theme changes', async () => {
    document.documentElement.setAttribute('theme', 'dark');
    const component = render(<App />);
    const callsBeforeLightTheme = monacoMocks.setTheme.mock.calls.length;

    act(() => document.documentElement.setAttribute('theme', 'light'));
    await waitFor(() => {
      expect(component.container.querySelector('.herd-app')?.getAttribute('data-theme')).toBe('light');
    });
    expect(monacoMocks.setTheme.mock.calls.slice(callsBeforeLightTheme)).toEqual([['light']]);

    const callsBeforeDarkTheme = monacoMocks.setTheme.mock.calls.length;
    act(() => document.documentElement.setAttribute('theme', 'dark'));
    await waitFor(() => {
      expect(component.container.querySelector('.herd-app')?.getAttribute('data-theme')).toBe('dark');
    });
    expect(monacoMocks.setTheme.mock.calls.slice(callsBeforeDarkTheme)).toEqual([['vs-dark']]);
  });

  it('immediately redraws visible editors once for each theme change', async () => {
    document.documentElement.setAttribute('theme', 'dark');
    render(<App />);
    vi.clearAllMocks();

    act(() => document.documentElement.setAttribute('theme', 'light'));
    await waitFor(() => expect(monacoMocks.setTheme).toHaveBeenCalledWith('light'));

    expect(monacoMocks.renderVisibleEditor).toHaveBeenCalledOnce();
    expect(monacoMocks.renderVisibleEditor).toHaveBeenCalledWith(true);
    expect(monacoMocks.renderHiddenEditor).not.toHaveBeenCalled();
    expect(monacoMocks.setTheme.mock.invocationCallOrder[0])
      .toBeLessThan(monacoMocks.renderVisibleEditor.mock.invocationCallOrder[0]);

    vi.clearAllMocks();
    act(() => document.documentElement.setAttribute('theme', 'light'));
    await new Promise<void>((resolve) => queueMicrotask(() => resolve()));

    expect(monacoMocks.setTheme).not.toHaveBeenCalled();
    expect(monacoMocks.renderVisibleEditor).not.toHaveBeenCalled();
  });

  it('applies the current theme when Monaco becomes available', async () => {
    document.documentElement.setAttribute('theme', 'light');
    monacoMocks.instance = null;
    const component = render(<App />);

    expect(monacoMocks.setTheme).not.toHaveBeenCalled();

    monacoMocks.instance = {
      editor: {
        getEditors: monacoMocks.getEditors,
        setTheme: monacoMocks.setTheme,
      },
    };
    component.rerender(<App />);

    await waitFor(() => expect(monacoMocks.setTheme).toHaveBeenCalledWith('light'));
    expect(monacoMocks.renderVisibleEditor).toHaveBeenCalledWith(true);
  });
});
