import { describe, expect, it, vi, afterEach, beforeEach } from 'vitest';
import { act, fireEvent, render, waitFor } from '@testing-library/react';
import { StrictMode, useState, type ChangeEvent, type ReactNode, type SetStateAction } from 'react';

import Default from '..';
import { InterfaceProvider } from '../../../providers/interface';

import type { openFiles } from '../types';

type MockSelectItem = {
  text: string;
  value: string;
};

const herdMocks = vi.hoisted(() => ({
  fetch_json: vi.fn(),
  fetch_raw: vi.fn(),
  jerdIt: vi.fn(),
  jerdAsPromise: vi.fn()
}));
const catalogueMocks = vi.hoisted(() => ({ loadCatalogueIndex: vi.fn() }));
const localStorageMocks = vi.hoisted(() => ({
  getItem: vi.fn(),
  setItem: vi.fn(),
  onQuotaExceeded: vi.fn()
}));

vi.mock('../../../services/herd', () => herdMocks);
vi.mock('../records', async (importOriginal) => ({
  ...(await importOriginal<typeof import('../records')>()),
  loadCatalogueIndex: catalogueMocks.loadCatalogueIndex,
}));
vi.mock('../../../components/editorView', () => ({
  default: ({
    language,
    openFiles,
    selectedFile,
    fileOptions,
    displayFileOptions,
    setOpenFiles,
    setSelectedFile,
  }: {
    language: 'litmus' | 'cat';
    openFiles: openFiles;
    selectedFile: string;
    fileOptions: MockSelectItem[];
    displayFileOptions: boolean;
    setOpenFiles: (value: SetStateAction<openFiles>) => void;
    setSelectedFile: (value: SetStateAction<string>) => void;
  }) => {
    const addedFile = language === 'cat' ? 'cats/extra.cat' : 'tests/extra.litmus';
    const includedCatFile = 'ArmARM-M.b/aarch64hwreqs.cat';

    return (
      <div data-testid={`${language}-editor`}>
        <span data-testid={`selected-${language}`}>{selectedFile}</span>
        <pre data-testid={`files-${language}`}>{JSON.stringify(openFiles)}</pre>
        <pre data-testid={`options-${language}`} data-visible={displayFileOptions}>
          {JSON.stringify(fileOptions)}
        </pre>
        <button
          type="button"
          data-testid={`add-${language}`}
          onClick={() => {
            setOpenFiles({
              ...openFiles,
              [addedFile]: {
                content: addedFile,
                modified: false,
                loading: false,
                modifiedFromOriginal: false,
                readOnly: false
              }
            });
            setSelectedFile(addedFile);
          }}
        >
          add
        </button>
        {language === 'cat' ? (
          <button
            type="button"
            data-testid="add-include-cat"
            onClick={() => {
              setOpenFiles({
                ...openFiles,
                [includedCatFile]: {
                  content: includedCatFile,
                  modified: false,
                  loading: false,
                  modifiedFromOriginal: false,
                  readOnly: true
                }
              });
              setSelectedFile(includedCatFile);
            }}
          >
            add include
          </button>
        ) : null}
        <button
          type="button"
          data-testid={`close-${language}`}
          onClick={() => {
            const nextOpenFiles = { ...openFiles };
            delete nextOpenFiles[selectedFile];
            setOpenFiles(nextOpenFiles);
            setSelectedFile(Object.keys(nextOpenFiles)[0] ?? '');
          }}
        >
          close
        </button>
      </div>
    );
  }
}));
vi.mock('../../../components/run-all/testsTable', () => ({
  default: ({
    runMultipleCampaigns,
  }: {
    runMultipleCampaigns: (litmuses: string[], setTestState: (test: string, state: string) => void) => { promise: Promise<void> };
  }) => {
    const [state, setState] = useState('');
    return (
      <>
        <button
          type="button"
          data-testid="run-all"
          onClick={() => {
            void runMultipleCampaigns(['tests/MP.litmus'], (_test, nextState) => setState(nextState)).promise;
          }}
        >
          run all
        </button>
        <output data-testid="run-all-state">{state}</output>
      </>
    );
  }
}));
vi.mock('../../../components/runGraph', () => ({
  RunGraph: ({ dot, index, engine }: { dot: string; index: number; engine?: string }) => (
    <li data-index={index} data-engine={engine}>{dot}</li>
  ),
}));
vi.mock('@monaco-editor/react', () => ({
  Editor: ({ value }: { value?: string }) => <output data-testid="config-value">{value}</output>,
}));
vi.mock('@herd/ui', () => ({
  Alert: ({ children }: { children?: ReactNode }) => (
    <div role="alert">{children}</div>
  ),
  Button: ({
    children,
    className,
    disabled,
    id,
    onClick,
  }: {
    children?: ReactNode;
    className?: string;
    disabled?: boolean;
    id?: string;
    onClick?: () => void;
  }) => (
    <button className={className} type="button" id={id} disabled={disabled} onClick={onClick}>{children}</button>
  ),
  Dropdown: ({ children }: { children?: ReactNode }) => (
    <div>{children}</div>
  ),
  FileSelect: ({ 'data-testid': dataTestId }: { 'data-testid'?: string }) => (
    <input data-testid={dataTestId} type="file" />
  ),
  HorizontalTabs: ({ children }: { children?: ReactNode }) => (
    <div>{children}</div>
  ),
  Modal: ({ children }: { children?: ReactNode }) => <div>{children}</div>,
  Progress: () => <progress />,
  Select: ({
    items,
    selected,
    selectChangeHandler,
    'data-testid': dataTestId,
  }: {
    items?: MockSelectItem[];
    selected?: string;
    selectChangeHandler?: (event: { value: string }) => void;
    'data-testid'?: string;
  }) => (
    <select
      data-testid={dataTestId}
      value={selected}
      onChange={(event: ChangeEvent<HTMLSelectElement>) => {
        selectChangeHandler?.({ value: event.target.value });
      }}
    >
      {items?.map((item) => (
        <option key={item.value} value={item.value}>
          {item.text}
        </option>
      ))}
    </select>
  )
}));
vi.mock('../../../utils/localstorage', () => ({
  LocalStorage: {
    quotaExceededHandlers: [],
    getItem: localStorageMocks.getItem,
    setItem: localStorageMocks.setItem,
    onQuotaExceeded: localStorageMocks.onQuotaExceeded
  }
}));

describe('Default', () => {

  afterEach(() => {
    vi.resetAllMocks();
  });

  beforeEach(() => {
    window.history.replaceState({}, '', '/');
    localStorageMocks.getItem.mockReturnValue(null);
    catalogueMocks.loadCatalogueIndex.mockResolvedValue({
      defaultCatalogue: 'aarch64',
      catalogues: [
        { id: 'aarch64', label: 'AArch64', shelf: 'catalogue/aarch64/shelf.json', defaults: { cat: 'cats/sc.cat', cfg: 'cfgs/new-web.cfg', test: 'tests/MP.litmus' } },
        { id: 'aarch64-MTE', label: 'AArch64 MTE', shelf: 'catalogue/aarch64-MTE/shelf.json', defaults: { cat: 'cats/aarch64-MTE.cat', cfg: 'cfgs/web-MTE.cfg', test: 'tests/Wt+RtWtRt.litmus' } },
        { id: 'aarch64-ETS3', label: 'AArch64 ETS3', shelf: 'catalogue/aarch64-ETS3/shelf.json', defaults: { cat: 'cats/sc.cat', cfg: 'cfgs/new-web.cfg', test: 'tests/MP.litmus' } },
        { id: 'x86', label: 'X86', shelf: 'catalogue/x86/shelf.json', defaults: { cat: 'cats/sc.cat', cfg: 'cfgs/new-web.cfg', test: 'tests/MP.litmus' } },
      ],
    });
    herdMocks.fetch_json.mockResolvedValue({"record": "X86", "cats": ["cats/sc.cat"], "illustrative_tests": ["tests/MP.litmus"], "bells": null, "compatibilities": null, "cfgs": ["cfgs/new-web.cfg"]});
    herdMocks.fetch_raw.mockResolvedValue("");
  });

  it('renders correctly', async () => {
    const component = render(<Default />);
    expect(component).toBeTruthy();

    await waitFor(() => {
      expect(herdMocks.fetch_json).toHaveBeenCalledWith('catalogue/aarch64/shelf.json');
      expect(window.location.search).toBe('?catalogue_directory=AArch64&cat=sc&test=MP');
      expect(component.getByText('Configuration').classList.contains('default__action-button-label')).toBe(true);
      expect(component.getByText('Run all tests').classList.contains('default__action-button-label')).toBe(true);
    });
  });

  it.each([
    {
      name: 'retains earlier releases',
      cats: ['cats/sc.cat', 'cats/sc-v00.cat', 'cats/ArmARM-N.a/sc.cat', 'cats/ArmARM-M.d/sc.cat'],
      visible: ['cats/sc.cat', 'cats/ArmARM-M.d/sc.cat'],
    },
    {
      name: 'keeps the canonical model accessible when it is the only choice',
      cats: ['cats/sc.cat', 'cats/ArmARM-N.a/sc.cat'],
      visible: ['cats/sc.cat'],
    },
  ])('filters picker choices while preserving a shared model alias: $name', async ({ cats, visible }) => {
    window.history.replaceState({}, '', '/?cat=ArmARM-N.a%2Fsc&test=MP');
    herdMocks.fetch_json.mockResolvedValue({
      record: 'AArch64',
      cats,
      illustrative_tests: ['tests/MP.litmus'],
      cfgs: ['cfgs/new-web.cfg'],
    });

    const component = render(<Default />);

    await waitFor(() => {
      expect(component.getByTestId('selected-cat').textContent).toBe('cats/ArmARM-N.a/sc.cat');
      expect(herdMocks.fetch_raw).toHaveBeenCalledWith('catalogue/aarch64/cats/ArmARM-N.a/sc.cat');
      expect(JSON.parse(component.getByTestId('options-cat').textContent!)).toEqual(
        visible.map(value => ({ text: value, value })),
      );
      expect(component.getByTestId('options-cat').getAttribute('data-visible')).toBe('true');
      expect(window.location.search).toContain('cat=ArmARM-N.a%2Fsc');
    });
  });

  it('hides the model picker when only the default remains after filtering', async () => {
    herdMocks.fetch_json.mockResolvedValue({
      record: 'AArch64',
      cats: ['cats/sc.cat', 'cats/sc-v00.cat', 'cats/ArmARM-N.a/sc.cat'],
      illustrative_tests: ['tests/MP.litmus'],
      cfgs: ['cfgs/new-web.cfg'],
    });

    const component = render(<Default />);

    await waitFor(() => {
      expect(component.getByTestId('selected-cat').textContent).toBe('cats/sc.cat');
      expect(component.getByTestId('options-cat').textContent).toBe('[]');
      expect(component.getByTestId('options-cat').getAttribute('data-visible')).toBe('false');
    });
  });

  it('uses a single custom catalogue and its explicit defaults without assuming AArch64', async () => {
    catalogueMocks.loadCatalogueIndex.mockResolvedValue({
      defaultCatalogue: 'x86-only',
      catalogues: [{
        id: 'x86-only',
        label: 'Custom X86',
        shelf: 'catalogue/x86-only/shelf.json',
        defaults: { cat: 'cats/selected.cat', cfg: 'cfgs/selected.cfg', test: 'tests/selected.litmus' },
      }],
    });
    herdMocks.fetch_json.mockResolvedValue({
      record: 'Ignored display name',
      cats: ['cats/first.cat', 'cats/selected.cat'],
      cfgs: ['cfgs/first.cfg', 'cfgs/selected.cfg'],
      illustrative_tests: ['tests/first.litmus', 'tests/selected.litmus'],
      bells: null,
      compatibilities: null,
    });
    herdMocks.fetch_raw.mockImplementation((path: string) => Promise.resolve(`content:${path}`));

    const component = render(<Default />);

    await waitFor(() => {
      expect(component.getByTestId('select-record')).toHaveProperty('value', 'x86-only');
      expect(component.getByTestId('select-record').textContent).toContain('Custom X86');
      expect(herdMocks.fetch_json).toHaveBeenCalledWith('catalogue/x86-only/shelf.json');
      expect(herdMocks.fetch_raw).toHaveBeenCalledWith('catalogue/x86-only/cfgs/selected.cfg');
      expect(herdMocks.fetch_raw).toHaveBeenCalledWith('catalogue/x86-only/cats/selected.cat');
      expect(herdMocks.fetch_raw).toHaveBeenCalledWith('catalogue/x86-only/tests/selected.litmus');
      expect(herdMocks.fetch_json).not.toHaveBeenCalledWith('catalogue/aarch64/shelf.json');
      expect(window.location.search).toBe('?catalogue_directory=Custom+X86&cat=selected&test=selected');
    });
  });

  it('reports a missing catalogue index without mounting a partial workbench', async () => {
    catalogueMocks.loadCatalogueIndex.mockRejectedValue(new Error('HTTP 404'));

    const component = render(<StrictMode><Default /></StrictMode>);

    await waitFor(() => {
      expect(component.getByRole('alert').textContent).toContain('Failed to load the catalogue index: HTTP 404');
      expect(component.queryByTestId('select-record')).toBeNull();
      expect(herdMocks.fetch_json).not.toHaveBeenCalled();
    });
  });

  it('loads cat and test files requested by URL params', async () => {
    window.history.replaceState(
      {},
      '',
      '/architectures/tools/herd7/?catalogue_directory=AArch64+MTE&cat=aarch64-MTE&test=Wt%2BRtWtRt&test=coWR-mte',
    );
    herdMocks.fetch_json.mockResolvedValue({
      record: "AArch64 MTE",
      cats: ["cats/aarch64-MTE.cat"],
      illustrative_tests: ["tests/Wt+RtWtRt.litmus", "tests/coWR-mte.litmus"],
      bells: null,
      compatibilities: null,
      cfgs: ["cfgs/web-MTE.cfg"]
    });
    herdMocks.fetch_raw.mockImplementation((path: string) => Promise.resolve(`content:${path}`));

    render(<Default />);

    await waitFor(() => {
      expect(herdMocks.fetch_json).toHaveBeenCalledWith('catalogue/aarch64-MTE/shelf.json');
      expect(herdMocks.fetch_raw).toHaveBeenCalledWith('catalogue/aarch64-MTE/cfgs/web-MTE.cfg');
      expect(herdMocks.fetch_raw).toHaveBeenCalledWith('catalogue/aarch64-MTE/cats/aarch64-MTE.cat');
      expect(herdMocks.fetch_raw).toHaveBeenCalledWith('catalogue/aarch64-MTE/tests/Wt+RtWtRt.litmus');
      expect(herdMocks.fetch_raw).toHaveBeenCalledWith('catalogue/aarch64-MTE/tests/coWR-mte.litmus');
      expect(window.location.search).toBe('?catalogue_directory=AArch64+MTE&cat=aarch64-MTE&test=Wt%2BRtWtRt&test=coWR-mte');
    });
  });

  it('keeps nested cat files selected after loading from URL params', async () => {
    window.history.replaceState(
      {},
      '',
      '/architectures/tools/herd7/?catalogue_directory=AArch64&cat=ArmARM-M.a%2Faarch64&test=MP',
    );
    herdMocks.fetch_json.mockResolvedValue({
      record: "AArch64",
      cats: [
        "cats/sc.cat",
        "cats/aarch64.cat",
        "cats/ArmARM-L.b/aarch64.cat",
        "cats/ArmARM-M.a/aarch64.cat",
        "cats/ArmARM-M.b/aarch64.cat",
      ],
      illustrative_tests: ["tests/MP.litmus"],
      bells: null,
      compatibilities: null,
      cfgs: ["cfgs/new-web.cfg"]
    });
    herdMocks.fetch_raw.mockImplementation((path: string) => Promise.resolve(`content:${path}`));

    render(<Default />);

    await waitFor(() => {
      expect(herdMocks.fetch_json).toHaveBeenCalledWith('catalogue/aarch64/shelf.json');
      expect(herdMocks.fetch_raw).toHaveBeenCalledWith('catalogue/aarch64/cats/ArmARM-M.a/aarch64.cat');
      expect(document.querySelector('[data-testid="selected-cat"]')?.textContent).toBe('cats/ArmARM-M.a/aarch64.cat');
      expect(window.location.search).toBe('?catalogue_directory=AArch64&cat=ArmARM-M.a%2Faarch64&test=MP');
    });

    fireEvent.click(document.querySelector('#runSingleTestButton')!);

    await waitFor(() => {
      expect(herdMocks.jerdIt).toHaveBeenCalledWith(
        '',
        'content:catalogue/aarch64/cats/ArmARM-M.a/aarch64.cat',
        'content:catalogue/aarch64/tests/MP.litmus',
        'content:catalogue/aarch64/cfgs/new-web.cfg',
        'ArmARM-M.a/',
      );
    });
  });

  it('passes the nested cat include base when running all tests', async () => {
    window.history.replaceState(
      {},
      '',
      '/architectures/tools/herd7/?catalogue_directory=AArch64&cat=ArmARM-M.a%2Faarch64&test=MP',
    );
    herdMocks.fetch_json.mockResolvedValue({
      record: "AArch64",
      cats: [
        "cats/sc.cat",
        "cats/aarch64.cat",
        "cats/ArmARM-M.a/aarch64.cat",
      ],
      illustrative_tests: ["tests/MP.litmus"],
      bells: null,
      compatibilities: null,
      cfgs: ["cfgs/new-web.cfg"]
    });
    herdMocks.fetch_raw.mockImplementation((path: string) => Promise.resolve(`content:${path}`));
    herdMocks.jerdAsPromise.mockResolvedValue({ output: 'Ok\n', dotOutputs: [], dotcom: undefined });

    render(<Default />);

    await waitFor(() => {
      expect(document.querySelector('[data-testid="selected-cat"]')?.textContent).toBe('cats/ArmARM-M.a/aarch64.cat');
    });

    fireEvent.click(document.querySelector('[data-testid="run-all"]')!);

    await waitFor(() => {
      expect(herdMocks.jerdAsPromise).toHaveBeenCalledWith(
        '',
        'content:catalogue/aarch64/cats/ArmARM-M.a/aarch64.cat',
        'content:catalogue/aarch64/tests/MP.litmus',
        'content:catalogue/aarch64/cfgs/new-web.cfg',
        'ArmARM-M.a/',
      );
    });
  });

  it('reports a rejected simulator run as an error to the campaign table', async () => {
    herdMocks.jerdAsPromise.mockRejectedValue(new Error('invalid model'));

    const component = render(<Default />);
    await waitFor(() => expect(component.getByLabelText('Workbench status').textContent).toContain('Ready'));

    fireEvent.click(component.getByTestId('run-all'));

    await waitFor(() => {
      expect(herdMocks.jerdAsPromise).toHaveBeenCalled();
      expect(component.getByTestId('run-all-state').textContent).toBe('ERROR');
    });
  });

  it('keeps opened weblib include cats in the share URL', async () => {
    window.history.replaceState(
      {},
      '',
      '/architectures/tools/herd7/?catalogue_directory=AArch64&cat=ArmARM-M.b%2Faarch64&test=MP',
    );
    herdMocks.fetch_json.mockResolvedValue({
      record: "AArch64",
      cats: [
        "cats/sc.cat",
        "cats/aarch64.cat",
        "cats/ArmARM-M.b/aarch64.cat",
      ],
      illustrative_tests: ["tests/MP.litmus"],
      bells: null,
      compatibilities: null,
      cfgs: ["cfgs/new-web.cfg"]
    });
    herdMocks.fetch_raw.mockImplementation((path: string) => Promise.resolve(`content:${path}`));

    render(<Default />);

    await waitFor(() => {
      expect(document.querySelector('[data-testid="selected-cat"]')?.textContent).toBe('cats/ArmARM-M.b/aarch64.cat');
      expect(window.location.search).toBe('?catalogue_directory=AArch64&cat=ArmARM-M.b%2Faarch64&test=MP');
    });

    fireEvent.click(document.querySelector('[data-testid="add-include-cat"]')!);

    await waitFor(() => {
      expect(document.querySelector('[data-testid="selected-cat"]')?.textContent).toBe('ArmARM-M.b/aarch64hwreqs.cat');
      expect(window.location.search).toBe('?catalogue_directory=AArch64&cat=ArmARM-M.b%2Faarch64hwreqs&cat=ArmARM-M.b%2Faarch64&test=MP');
    });
  });

  it('reloads opened weblib include cats from URL params', async () => {
    window.history.replaceState(
      {},
      '',
      '/architectures/tools/herd7/?catalogue_directory=AArch64&cat=ArmARM-M.b%2Faarch64hwreqs&cat=ArmARM-M.b%2Faarch64&test=MP',
    );
    herdMocks.fetch_json.mockResolvedValue({
      record: "AArch64",
      cats: [
        "cats/sc.cat",
        "cats/aarch64.cat",
        "cats/ArmARM-M.b/aarch64.cat",
      ],
      illustrative_tests: ["tests/MP.litmus"],
      bells: null,
      compatibilities: null,
      cfgs: ["cfgs/new-web.cfg"]
    });
    herdMocks.fetch_raw.mockImplementation((path: string) => Promise.resolve(`content:${path}`));

    render(<Default />);

    await waitFor(() => {
      expect(herdMocks.fetch_raw).toHaveBeenCalledWith('weblib/ArmARM-M.b/aarch64hwreqs.cat');
      expect(herdMocks.fetch_raw).toHaveBeenCalledWith('catalogue/aarch64/cats/ArmARM-M.b/aarch64.cat');
      expect(document.querySelector('[data-testid="selected-cat"]')?.textContent).toBe('ArmARM-M.b/aarch64hwreqs.cat');
      expect(window.location.search).toBe('?catalogue_directory=AArch64&cat=ArmARM-M.b%2Faarch64hwreqs&cat=ArmARM-M.b%2Faarch64&test=MP');
    });
  });

  it('updates the share URL when files are opened and closed', async () => {
    render(<Default />);

    await waitFor(() => {
      expect(window.location.search).toBe('?catalogue_directory=AArch64&cat=sc&test=MP');
    });

    fireEvent.click(document.querySelector('[data-testid="add-litmus"]')!);

    await waitFor(() => {
      expect(window.location.search).toBe('?catalogue_directory=AArch64&cat=sc&test=extra&test=MP');
    });

    fireEvent.click(document.querySelector('[data-testid="close-litmus"]')!);

    await waitFor(() => {
      expect(window.location.search).toBe('?catalogue_directory=AArch64&cat=sc&test=MP');
    });
  });

  it('does not let an obsolete catalogue request replace newer files or report its failure', async () => {
    const pendingOldFiles: Array<{ path: string; resolve: (value: string) => void; reject: (reason: Error) => void }> = [];
    herdMocks.fetch_json.mockImplementation((path: string) => Promise.resolve({
      record: path.includes('x86') ? 'X86' : 'AArch64',
      cats: ['cats/sc.cat'],
      illustrative_tests: ['tests/MP.litmus'],
      bells: null,
      compatibilities: null,
      cfgs: ['cfgs/new-web.cfg'],
    }));
    herdMocks.fetch_raw.mockImplementation((path: string) => {
      if (path.startsWith('catalogue/aarch64/') && !path.includes('/cfgs/')) {
        return new Promise<string>((resolve, reject) => {
          pendingOldFiles.push({ path, resolve, reject });
        });
      }
      return Promise.resolve(`new:${path}`);
    });

    const component = render(<InterfaceProvider><Default /></InterfaceProvider>);
    await waitFor(() => expect(pendingOldFiles).toHaveLength(2));

    fireEvent.change(component.getByTestId('select-record'), { target: { value: 'x86' } });
    await waitFor(() => {
      expect(component.getByTestId('files-cat').textContent).toContain('new:catalogue/x86/cats/sc.cat');
      expect(component.getByTestId('files-litmus').textContent).toContain('new:catalogue/x86/tests/MP.litmus');
      expect(component.getByTestId('config-value').textContent).toBe('new:catalogue/x86/cfgs/new-web.cfg');
    });

    await act(async () => {
      pendingOldFiles[0].resolve(`old:${pendingOldFiles[0].path}`);
      pendingOldFiles[1].reject(new Error('old request failed'));
      await Promise.resolve();
    });

    await waitFor(() => {
      expect(component.getByTestId('select-record')).toHaveProperty('value', 'x86');
      expect(component.getByTestId('files-cat').textContent).toContain('new:catalogue/x86/cats/sc.cat');
      expect(component.getByTestId('files-litmus').textContent).toContain('new:catalogue/x86/tests/MP.litmus');
      expect(component.getByTestId('config-value').textContent).toBe('new:catalogue/x86/cfgs/new-web.cfg');
      expect(component.queryByRole('alert')).toBeNull();
    });
  });

  it('does not let an obsolete configuration download replace a newer record configuration', async () => {
    let resolveOldConfig!: (value: string) => void;
    let aarch64ConfigRequests = 0;
    herdMocks.fetch_json.mockImplementation((path: string) => Promise.resolve({
      record: path.includes('x86') ? 'X86' : 'AArch64',
      cats: ['cats/sc.cat'],
      illustrative_tests: ['tests/MP.litmus'],
      bells: null,
      compatibilities: null,
      cfgs: ['cfgs/new-web.cfg'],
    }));
    herdMocks.fetch_raw.mockImplementation((path: string) => {
      if (path === 'catalogue/aarch64/cfgs/new-web.cfg') {
        aarch64ConfigRequests += 1;
        if (aarch64ConfigRequests === 1) {
          return new Promise<string>((resolve) => { resolveOldConfig = resolve; });
        }
        return Promise.resolve('new aarch64 configuration');
      }
      return Promise.resolve(`new:${path}`);
    });

    const component = render(<Default />);
    await waitFor(() => expect(resolveOldConfig).toBeTypeOf('function'));

    fireEvent.change(component.getByTestId('select-record'), { target: { value: 'x86' } });
    await waitFor(() => expect(component.getByTestId('config-value').textContent).toBe('new:catalogue/x86/cfgs/new-web.cfg'));

    fireEvent.change(component.getByTestId('select-record'), { target: { value: 'aarch64' } });
    await waitFor(() => expect(component.getByTestId('config-value').textContent).toBe('new aarch64 configuration'));

    await act(async () => {
      resolveOldConfig('old configuration');
      await Promise.resolve();
    });

    await waitFor(() => expect(component.getByTestId('config-value').textContent).toBe('new aarch64 configuration'));
  });

  it('allows a successful empty configuration file to run the selected inputs', async () => {
    herdMocks.fetch_raw.mockImplementation((path: string) => Promise.resolve(
      path.endsWith('/cfgs/new-web.cfg') ? '' : `content:${path}`,
    ));

    const component = render(<Default />);
    await waitFor(() => expect(component.getByLabelText('Workbench status').textContent).toContain('Ready'));

    fireEvent.click(component.container.querySelector('#runSingleTestButton')!);

    await waitFor(() => {
      expect(herdMocks.jerdIt).toHaveBeenCalledWith(
        '',
        'content:catalogue/aarch64/cats/sc.cat',
        'content:catalogue/aarch64/tests/MP.litmus',
        '',
        '',
      );
    });
  });

  it('retains a failed selected file as an unavailable input and disables simulation', async () => {
    herdMocks.fetch_raw.mockImplementation((path: string) => {
      if (path.endsWith('/cats/sc.cat')) {
        return Promise.reject(new Error('HTTP 404 Not Found'));
      }
      return Promise.resolve(`content:${path}`);
    });

    const component = render(<InterfaceProvider><Default /></InterfaceProvider>);

    await waitFor(() => {
      expect(component.getByTestId('files-cat').textContent).toContain('"content":""');
      expect(component.getByTestId('files-cat').textContent).toContain('Failed to load file cats/sc.cat');
      expect(component.getByRole('alert').textContent).toContain('Failed to load file cats/sc.cat');
    });

    expect(component.getByLabelText('Workbench status').textContent).toContain('Input unavailable');
    expect(component.container.querySelector('#runSingleTestButton')).toHaveProperty('disabled', true);
    expect(herdMocks.jerdIt).not.toHaveBeenCalled();
  });

  it('renders each runtime output chunk once under Strict Mode', async () => {
    herdMocks.jerdIt.mockImplementation(() => {
      const callbacks = window as unknown as { herd_output: (output: string) => void };
      callbacks.herd_output('Ok\n');
      callbacks.herd_output('DOTCOM   dot  \n');
      callbacks.herd_output('digraph G {\n');
      callbacks.herd_output('}\n');
      callbacks.herd_output('DOTEND \n');
    });

    const component = render(<StrictMode><Default /></StrictMode>);
    await waitFor(() => expect(component.getByLabelText('Workbench status').textContent).toContain('Ready'));

    fireEvent.click(component.container.querySelector('#runSingleTestButton')!);

    await waitFor(() => expect(component.container.querySelector('#herdOutput')?.textContent).toContain('Ok'));
    expect(component.container.querySelector('#herdOutput')?.textContent).toBe('Ok\n');
    expect(component.getByRole('heading', { name: 'Architecturally allowed executions' })).toBeTruthy();
    expect(component.getByText('Review Herd output and generated architecturally allowed executions for the current run.')).toBeTruthy();
    expect(component.container.querySelectorAll('#outputImagesList > li')).toHaveLength(1);
    expect(component.container.querySelector('#outputImagesList > li')?.getAttribute('data-engine')).toBe('dot');

    herdMocks.jerdIt.mockImplementation(() => {
      const callbacks = window as unknown as { herd_output: (output: string) => void };
      callbacks.herd_output('digraph H {\n');
      callbacks.herd_output('}\n');
      callbacks.herd_output('DOTEND \n');
    });
    fireEvent.click(component.container.querySelector('#runSingleTestButton')!);
    await waitFor(() => expect(component.container.querySelector('#outputImagesList > li')?.textContent).toContain('digraph H'));
    expect(component.container.querySelector('#outputImagesList > li')?.hasAttribute('data-engine')).toBe(false);
  });

  it('restores the previous record when a catalogue is unavailable', async () => {
    herdMocks.fetch_json.mockImplementation((path: string) => {
      if (path.includes('aarch64-ETS3')) {
        return Promise.reject(new Error('missing catalogue'));
      }

      return Promise.resolve({
        record: "AArch64",
        cats: ["cats/sc.cat"],
        illustrative_tests: ["tests/MP.litmus"],
        bells: null,
        compatibilities: null,
        cfgs: ["cfgs/new-web.cfg"]
      });
    });

    const component = render(
      <InterfaceProvider>
        <Default />
      </InterfaceProvider>,
    );
    await waitFor(() => expect(component.getByTestId('select-record')).toBeTruthy());
    const recordSelect = component.getByTestId('select-record') as HTMLSelectElement;

    await waitFor(() => {
      expect(window.location.search).toBe('?catalogue_directory=AArch64&cat=sc&test=MP');
    });
    fireEvent.change(recordSelect, { target: { value: 'aarch64-ETS3' } });

    await waitFor(() => {
      expect(recordSelect.value).toBe('aarch64');
      expect(window.location.search).toBe('?catalogue_directory=AArch64&cat=sc&test=MP');
      expect(component.getByRole('alert').textContent).toContain(
        'AArch64 ETS3 is unavailable in the installed Herdtools catalogue.',
      );
    });
  });

  it('recovers from an unavailable catalogue in the URL under Strict Mode', async () => {
    window.history.replaceState(
      {},
      '',
      '/architectures/tools/herd7/?catalogue_directory=AArch64+ETS3',
    );
    herdMocks.fetch_json.mockImplementation((path: string) => {
      if (path.includes('aarch64-ETS3')) {
        return Promise.reject(new Error('missing catalogue'));
      }

      return Promise.resolve({
        record: "AArch64",
        cats: ["cats/sc.cat"],
        illustrative_tests: ["tests/MP.litmus"],
        bells: null,
        compatibilities: null,
        cfgs: ["cfgs/new-web.cfg"]
      });
    });

    const component = render(
      <StrictMode>
        <InterfaceProvider>
          <Default />
        </InterfaceProvider>
      </StrictMode>,
    );

    await waitFor(() => {
      expect((component.getByTestId('select-record') as HTMLSelectElement).value).toBe('aarch64');
      expect(window.location.search).toBe('?catalogue_directory=AArch64&cat=sc&test=MP');
      expect(component.getByRole('alert').textContent).toContain(
        'AArch64 ETS3 is unavailable in the installed Herdtools catalogue.',
      );
      expect(component.getByLabelText('Workbench status').textContent).toContain('Ready to simulate');
    });
  });
});
