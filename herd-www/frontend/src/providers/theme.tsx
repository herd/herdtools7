import {
  useMonaco,
  type Monaco,
  type Theme as MonacoTheme,
} from '@monaco-editor/react';
import {
  createContext,
  type PropsWithChildren,
  useContext,
  useLayoutEffect,
  useMemo,
  useRef,
  useState,
} from 'react';

export type AppTheme = 'dark' | 'light';
export type UiTheme = 'dark' | 'default';

type ThemeContextValue = {
  uiTheme: UiTheme;
  appTheme: AppTheme;
  monacoTheme: MonacoTheme;
};

export function toAppTheme(value: string | null): AppTheme {
  return value === 'light' ? 'light' : 'dark';
}

export function toUiTheme(theme: AppTheme): UiTheme {
  return theme === 'light' ? 'default' : 'dark';
}

export function toMonacoTheme(theme: AppTheme): MonacoTheme {
  return theme === 'light' ? 'light' : 'vs-dark';
}

const defaultTheme = toAppTheme(
  typeof document === 'undefined'
    ? null
    : document.documentElement.getAttribute('theme'),
);

const ThemeContext = createContext<ThemeContextValue>({
  uiTheme: toUiTheme(defaultTheme),
  appTheme: defaultTheme,
  monacoTheme: toMonacoTheme(defaultTheme),
});

export function ThemeProvider({ children }: PropsWithChildren) {
  const [appTheme, setAppTheme] = useState<AppTheme>(() =>
    toAppTheme(document.documentElement.getAttribute('theme')),
  );
  const monaco = useMonaco();
  const appliedMonacoTheme = useRef<{
    instance: Monaco;
    theme: MonacoTheme;
  } | null>(null);

  useLayoutEffect(() => {
    const root = document.documentElement;
    const updateTheme = () => {
      const nextTheme = toAppTheme(root.getAttribute('theme'));
      const nextMonacoTheme = toMonacoTheme(nextTheme);

      if (
        monaco &&
        (appliedMonacoTheme.current?.instance !== monaco ||
          appliedMonacoTheme.current.theme !== nextMonacoTheme)
      ) {
        monaco.editor.setTheme(nextMonacoTheme);

        // Monaco normally redraws its view layers on the next animation frame.
        // Flush visible editors so the theme change is painted as one frame.
        monaco.editor.getEditors().forEach((editor) => {
          const domNode = editor.getDomNode();
          if (
            domNode?.isConnected &&
            domNode.getClientRects().length > 0
          ) {
            editor.render(true);
          }
        });

        appliedMonacoTheme.current = {
          instance: monaco,
          theme: nextMonacoTheme,
        };
      }

      setAppTheme((currentTheme) =>
        currentTheme === nextTheme ? currentTheme : nextTheme,
      );
    };
    const observer = new MutationObserver(updateTheme);

    updateTheme();
    observer.observe(root, {
      attributeFilter: ['theme'],
      attributes: true,
    });

    return () => observer.disconnect();
  }, [monaco]);

  const monacoTheme = toMonacoTheme(appTheme);

  const value = useMemo<ThemeContextValue>(
    () => ({
      uiTheme: toUiTheme(appTheme),
      appTheme,
      monacoTheme,
    }),
    [appTheme, monacoTheme],
  );

  return <ThemeContext.Provider value={value}>{children}</ThemeContext.Provider>;
}

export function useTheme(): ThemeContextValue {
  return useContext(ThemeContext);
}
