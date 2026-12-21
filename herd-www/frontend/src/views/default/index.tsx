import { Button, Select } from '@herd/ui';
import { Editor, OnChange } from '@monaco-editor/react';
import { SetStateAction, useEffect, useRef, useState } from 'react';

import { INotification, INTERFACE_ACTIONS, NOTIFICATIONS_TYPE } from '../../types/interface';

import { useHistory, useHistoryDispatch } from '../../hooks/history';
import { useInterface, useInterfaceDispatch } from '../../hooks/interface';
import { useTheme } from '../../providers/theme';

import { fetch_raw, fetch_json, jerdIt, jerdAsPromise } from '../../services/herd';

import { useLocalStorageState } from '../../utils/localStorageState';
import { getCatIncludeBase } from '../../utils/catIncludes';
import { getVisibleCatOptions, resolveCatSelections } from '../../utils/catSelections';

import EditorView from '../../components/editorView';
import History from '../../components/history';
import Notification from '../../components/notification';
import { Runs } from '../../components/runs';
import TestsTable, { TestState } from '../../components/run-all/testsTable';
import { Modal } from '@herd/ui';

import { IRunWithResult } from './campaign';

import { CatalogueIndex, loadCatalogueIndex, parseShelf } from './records';
import { openFiles } from './types';
import {
  buildSelectionUrl,
  parseUrlSelection,
  resolveFileSelections,
  resolveRecordSelection,
} from './url';

import './styles.scss';

type ChangeRecordOptions = {
  historyMethod?: "push" | "replace";
  requestedCats?: string[];
  requestedLitmuses?: string[];
  shouldSyncUrl?: boolean;
};

function Default() {
  const [catalogueIndex, setCatalogueIndex] = useState<CatalogueIndex>();
  const [error, setError] = useState<string>();

  useEffect(() => {
    let cancelled = false;
    void loadCatalogueIndex().then(index => {
      if (!cancelled) setCatalogueIndex(index);
    }).catch((error: unknown) => {
      if (!cancelled) setError(`Failed to load the catalogue index${error instanceof Error ? `: ${error.message}` : ''}`);
    });
    return () => { cancelled = true; };
  }, []);

  if (error) return <p role="alert">{error}</p>;
  if (!catalogueIndex) return <p role="status">Loading catalogues</p>;
  return <Workbench catalogueIndex={catalogueIndex} />;
}

function Workbench({ catalogueIndex }: { catalogueIndex: CatalogueIndex }) {
  const records = catalogueIndex.catalogues.map(({ id, label }) => ({ value: id, text: label }));
  const { uiTheme, monacoTheme } = useTheme();

  /**
   * How it works:
   *
   * 1. User clicks "run campaign" button which calls the "jerdIt" function. This function
   *    accepts 5 parameters in the following order: bellStr (still need to figure out what this is),
   *    catStr, litmusStr, cfgStr and catIncludeBase.
   *
   * 2. The jerdIt function (in /services/herd), calls a public/global function "runHerd" from the jerd.js file
   *    and uses the 5 abovementioned parameters. The catIncludeBase parameter tells runHerd where to resolve
   *    relative .cat includes from weblib using the selected model's release directory.
   *
   * 3. Once runHerd (in jerd.js) has done its magic, it will call one of our global functions:
   *      - herd_stderr (this will handle errors, thrown by the herdtools). We take care of this in handleError().
   *      - herd_output (this will accept output from the herdtools, line per line)
   *
   * 4. On the premise that everything went well and herd_output() is called from jerd.js, we analyse each line
   *    from the herd output and create a dot (see handleOutput()). This dot will be passed along to Graphviz
   *    to generate SVG files that represent the output.
   */

  const historyState = useHistory();
  const interfaceState = useInterface();

  const historyDispatch = useHistoryDispatch();
  const interfaceDispatch = useInterfaceDispatch();

  const [displayedRun, setDisplayedRun] = useState<IRunWithResult | undefined>(undefined);
  const [running, setRunning] = useState<boolean>(false);

  // variable to store selected record
  const [record, setRecord] = useState<string>(catalogueIndex.defaultCatalogue);
  const recordRef = useRef<string>(catalogueIndex.defaultCatalogue);
  const loadedRecordRef = useRef<string>(catalogueIndex.defaultCatalogue);
  const hasLoadedRecordRef = useRef<boolean>(false);
  const recordLoadRequestRef = useRef<number>(0);

  // variables to store cat and litmus options (available files)
  const [cat_options, setCatOptions] =
    useState<Array<{ text: string; value: string }>>();
  const [litmus_options, setLitmusOptions] =
    useState<Array<{ text: string; value: string }>>();

  // variables to store the selected cat and litmus files
  const [selectedCat, _setSelectedCat] = useState<string>('');
  const [selectedLitmus, _setSelectedLitmus] = useState<string>('');
  const selectedCatRef = useRef<string>('');
  const selectedLitmusRef = useRef<string>('');
  const openCatsRef = useRef<openFiles>({});
  const openLitmusesRef = useRef<openFiles>({});
  const suppressSelectedUrlSyncRef = useRef<boolean>(false);
  const scheduledUrlSyncRef = useRef<boolean>(false);

  function orderedOpenFiles(
    files: openFiles,
    selectedFile: string,
  ): string[] {
    const fileNames = Object.keys(files);

    if (selectedFile === '' || !fileNames.includes(selectedFile)) {
      return fileNames;
    }

    return [selectedFile].concat(
      fileNames.filter((fileName) => fileName !== selectedFile),
    );
  }

  function syncSelectionToUrl({
    record,
    cats,
    litmuses,
    historyMethod,
  }: {
    record: string;
    cats: string[];
    litmuses: string[];
    historyMethod: "push" | "replace";
  }) {
    const nextUrl = buildSelectionUrl({
      pathname: window.location.pathname,
      search: window.location.search,
      hash: window.location.hash,
      records,
      record,
      cats,
      litmuses,
    });
    const currentUrl = `${window.location.pathname}${window.location.search}${window.location.hash}`;

    if (nextUrl === currentUrl) {
      return;
    }

    if (historyMethod === "push") {
      window.history.pushState({}, '', nextUrl);
      return;
    }

    window.history.replaceState({}, '', nextUrl);
  }

  function scheduleUrlSync() {
    if (suppressSelectedUrlSyncRef.current || scheduledUrlSyncRef.current) return;
    scheduledUrlSyncRef.current = true;

    queueMicrotask(() => {
      scheduledUrlSyncRef.current = false;

      if (suppressSelectedUrlSyncRef.current === true) {
        return;
      }

      syncSelectionToUrl({
        record: recordRef.current,
        cats: orderedOpenFiles(openCatsRef.current, selectedCatRef.current),
        litmuses: orderedOpenFiles(openLitmusesRef.current, selectedLitmusRef.current),
        historyMethod: "push",
      });
    });
  }

  // wrap useState functions so URL sync can see the latest selection and tab set
  const setSelectedCat = (newCat: SetStateAction<string>) => {
    const resolvedCat =
      typeof newCat === "function" ? newCat(selectedCatRef.current) : newCat;
    selectedCatRef.current = resolvedCat;
    _setSelectedCat(resolvedCat);
    scheduleUrlSync();
  }

  const setSelectedLitmus = (newLitmus: SetStateAction<string>) => {
    const resolvedLitmus =
      typeof newLitmus === "function"
        ? newLitmus(selectedLitmusRef.current)
        : newLitmus;
    selectedLitmusRef.current = resolvedLitmus;
    _setSelectedLitmus(resolvedLitmus);
    scheduleUrlSync();
  }

  // variables to store currently open cats and litmuses
  const [openCats, _setOpenCats] = useState<openFiles>({});
  const [openLitmuses, _setOpenLitmuses] = useState<openFiles>({});

  const setOpenCats = (newCats: SetStateAction<openFiles>) => {
    const resolvedCats =
      typeof newCats === "function" ? newCats(openCatsRef.current) : newCats;
    openCatsRef.current = resolvedCats;
    _setOpenCats(resolvedCats);
    scheduleUrlSync();
  };

  const setOpenLitmuses = (newLitmuses: SetStateAction<openFiles>) => {
    const resolvedLitmuses =
      typeof newLitmuses === "function"
        ? newLitmuses(openLitmusesRef.current)
        : newLitmuses;
    openLitmusesRef.current = resolvedLitmuses;
    _setOpenLitmuses(resolvedLitmuses);
    scheduleUrlSync();
  };

  const [cfgs, setCfgs] = useLocalStorageState<{ [record: string]: string }>({}, 'cfgs');

  const [isLoading, setIsLoading] = useState<boolean>(true);

  const catFile = openCats[selectedCat];
  const litmusFile = openLitmuses[selectedLitmus];
  const canRun = !isLoading && cfgs[record] !== undefined &&
    catFile !== undefined && !catFile.loading && !catFile.error &&
    litmusFile !== undefined && !litmusFile.loading && !litmusFile.error;

  // File names are already resolved and deduplicated, with a catalogue default
  // when the URL has no matching selection. Replace tabs even across catalogues
  // that share file names, since their contents can differ.
  async function updateFileOptions(
    record: string,
    requestId: number,
    fileOptions: string[],
    fileNames: string[],
    setFileOptions: { (value: SetStateAction<{ text: string, value: string }[] | undefined>): void },
    setOpenFiles: { (value: SetStateAction<openFiles>): void },
    setSelectedFile: { (value: SetStateAction<string>): void },
  ) {
    setFileOptions(fileOptions.map(option => ({ text: option, value: option })));
    const filesToOpen = fileNames.map(fileName => ({
      fileName,
      webLib: !fileOptions.includes(fileName),
    }));

    const placeholderOpenFiles: openFiles = {};
    for (const file of filesToOpen) {
      placeholderOpenFiles[file.fileName] = { content: "Loading", modified: false, loading: true, modifiedFromOriginal: false, readOnly: file.webLib };
    }
    setOpenFiles(placeholderOpenFiles);
    setSelectedFile(fileNames[0]);

    const loadedFiles = await Promise.all(filesToOpen.map(async (file): Promise<[string, openFiles[string]]> => {
      try {
        const url = file.webLib
          ? `weblib/${file.fileName}`
          : `catalogue/${record}/${file.fileName}`;
        const fileContent = await fetch_raw(url);
        const fileData: openFiles[string] = {
          content: fileContent,
          modified: false,
          loading: false,
          modifiedFromOriginal: false,
          readOnly: file.webLib
        };

        return [file.fileName, fileData];
      } catch (error) {
        const message = `Failed to load file ${file.fileName}${error instanceof Error ? `: ${error.message}` : ''}`;
        if (requestId === recordLoadRequestRef.current) handleError(message, false);
        return [file.fileName, {
          content: '', modified: false, loading: false, error: message,
          modifiedFromOriginal: false, readOnly: file.webLib,
        }];
      }
    }));

    // A later selection owns the editors, even if its downloads finished first.
    if (requestId !== recordLoadRequestRef.current) {
      return;
    }

    setOpenFiles(Object.fromEntries(loadedFiles));
  }

  async function changeRecord(
    newRecord: string,
    options: ChangeRecordOptions = {},
  ): Promise<void> {
    const catalogue = catalogueIndex.catalogues.find(entry => entry.id === newRecord);
    if (!catalogue) return;
    const defaults = catalogue.defaults;
    const requestId = ++recordLoadRequestRef.current;
    const lastLoadedRecord = loadedRecordRef.current;

    setIsLoading(true);

    setRecord(newRecord);
    recordRef.current = newRecord;

    const loadConfig = !(newRecord in cfgs);

    // Clear the displayed run
    setDisplayedRun(undefined);

    // Fetch the shelf file corresponding to the selected record
    return fetch_json<unknown>(catalogue.shelf)
      .then(value => parseShelf(value, defaults))
      .then(async (shelf) => {
        if (requestId !== recordLoadRequestRef.current) {
          return;
        }

        // Fetch the config file specified by the shelf file
        if (loadConfig) {
          await fetch_raw(
            `catalogue/${newRecord}/${defaults.cfg}`
          )
            .then((cfgFile) => {
              if (requestId !== recordLoadRequestRef.current) {
                return;
              }
              // Set the config editor text to the contents of the file
              setCfgs((prevCfgs) => {
                return { ...prevCfgs, [newRecord]: cfgFile };
              });
            })
            .catch((error: unknown) => {
              if (requestId === recordLoadRequestRef.current) {
                handleError(
                  `Failed to load configuration file for this record ${defaults.cfg}${error instanceof Error ? `: ${error.message}` : ''}`,
                  false
                );
              }
            });
        }

        if (requestId !== recordLoadRequestRef.current) {
          return;
        }

        const resolvedCatsFromUrl = resolveCatSelections(
          options.requestedCats ?? [],
          shelf.cats,
        );
        const resolvedLitmusesFromUrl = resolveFileSelections(
          options.requestedLitmuses ?? [],
          shelf.illustrative_tests,
        );
        const resolvedCats = resolvedCatsFromUrl.length > 0 ? resolvedCatsFromUrl : [defaults.cat];
        const resolvedLitmuses = resolvedLitmusesFromUrl.matched.length > 0
          ? resolvedLitmusesFromUrl.matched : [defaults.test];

        suppressSelectedUrlSyncRef.current = true;

        // Update the lists of cat and litmus options with the data from the shelf
        const updateCats = updateFileOptions(
          newRecord,
          requestId,
          shelf.cats,
          resolvedCats,
          setCatOptions,
          setOpenCats,
          setSelectedCat
        );
        const updateTests = updateFileOptions(
          newRecord,
          requestId,
          shelf.illustrative_tests,
          resolvedLitmuses,
          setLitmusOptions,
          setOpenLitmuses,
          setSelectedLitmus
        );
        await Promise.all([updateCats, updateTests]);

        if (requestId !== recordLoadRequestRef.current) {
          return;
        }

        suppressSelectedUrlSyncRef.current = false;
        loadedRecordRef.current = newRecord;
        hasLoadedRecordRef.current = true;

        if (options.shouldSyncUrl === true) {
          syncSelectionToUrl({
            record: newRecord,
            cats: resolvedCats,
            litmuses: resolvedLitmuses,
            historyMethod: options.historyMethod ?? "push",
          });
        }

        setIsLoading(false);
      })
      .catch(() => {
        if (requestId !== recordLoadRequestRef.current) {
          return;
        }

        suppressSelectedUrlSyncRef.current = false;
        setRecord(lastLoadedRecord);
        recordRef.current = lastLoadedRecord;

        const recordLabel = records.find(({ value }) => value === newRecord)?.text ?? newRecord;
        handleError(
          `${recordLabel} is unavailable in the installed Herdtools catalogue.`,
          false,
        );

        if (!hasLoadedRecordRef.current && newRecord !== lastLoadedRecord) {
          return changeRecord(lastLoadedRecord, {
            historyMethod: "replace",
            shouldSyncUrl: true,
          });
        }

        if (options.shouldSyncUrl === true) {
          syncSelectionToUrl({
            record: lastLoadedRecord,
            cats: orderedOpenFiles(openCatsRef.current, selectedCatRef.current),
            litmuses: orderedOpenFiles(openLitmusesRef.current, selectedLitmusRef.current),
            historyMethod: "replace",
          });
        }

        setIsLoading(false);
      });
  }

  let current_dot: string | null = null;

  useEffect(() => {
    // eslint-disable-next-line  @typescript-eslint/no-explicit-any
    const win = window as any;
    win.herd_stderr = handleError;
    win.herd_output = handleOutput;
  });

  /**
   * useEffect hook to handle setting default values for displayed components
   * Only runs once
   */
  useEffect(() => {
    const loadSelectionFromLocation = async (
      historyMethod: "replace" | "push",
    ) => {
      const selection = parseUrlSelection(window.location.search);
      const selectedRecord =
        resolveRecordSelection(selection.record, records) ?? record;

      await changeRecord(selectedRecord, {
        historyMethod,
        requestedCats: selection.cats,
        requestedLitmuses: selection.litmuses,
        shouldSyncUrl: true
      });
    };

    void loadSelectionFromLocation("replace");

    const handlePopState = () => {
      void loadSelectionFromLocation("replace");
    };

    window.addEventListener("popstate", handlePopState);

    return () => {
      recordLoadRequestRef.current += 1;
      window.removeEventListener("popstate", handlePopState);
    };
  }, []);


  /********************/
  /* HELPER FUNCTIONS */
  /********************/

  /**
   * Complete the current dot string prior to rendering via Graphviz
   * @return {void}
   */
  const push_current_dot = (): void => {
    if (!current_dot) return;
    const dot = current_dot.trim();
    if (dot !== '') {
      setDisplayedRun((current) => {
        if (current === undefined) return current;
        return {
          ...current,
          output: {
            ...current.output,
            eventStructures: [...current.output.eventStructures, dot],
          },
        };
      });
    }
  };

  /**
   * Handle errors thrown by the herdtools
   * @param  {string}   err             The error message
   * @param  {boolean}  passthrough     Whether or not results should still be displayed
   * @return {void}
   */
  const handleError = (err: string, passthrough = true) => {
    if (err && err.trim().length) {
      interfaceDispatch({
        type: INTERFACE_ACTIONS.ADD_NOTIFICATION, notification: {
          id: Date.now(),
          message: err,
          type: NOTIFICATIONS_TYPE.ERROR,
        }
      });

      setRunning(false);
      if (!passthrough) {
        setDisplayedRun(undefined);
      }
    }
  };

  /**
   * Handle the output from the herdtools
   * @param  {string}   output
   * @return {void}
   */
  const handleOutput = (output: string) => {
    const dot_end = output.match(/^DOTEND /);
    const dot_start = output.match(/^DOTBEGIN /);
    const dot_com = output.match(/^DOTCOM /);
    const digraph = output.match(/^digraph /);

    if (dot_end !== null) {
      push_current_dot();
      current_dot = null;
    } else if (dot_start !== null) {
      push_current_dot();
      current_dot = '';
    } else if (dot_com != null) {
      const engine = output.match(/^DOTCOM\s+(\w+)/)?.[1];
      setDisplayedRun((current) => {
        if (current === undefined || engine === undefined) {
          return current;
        }

        return {
          ...current,
          output: {
            ...current.output,
            dotcom: engine,
          },
        };
      });
    } else if (digraph !== null) {
      push_current_dot();
      current_dot = output;
      current_dot += '  graph [ dpi = 72 ];\n';
    } else if (current_dot !== null) {
      current_dot += output;
    } else {
      setDisplayedRun((current) => {
        if (current === undefined) {
          return current;
        }
        return {
          ...current,
          output: { ...current.output, herd: current.output.herd + output },
        };
      });
    }
  };

  /**
   * Run a new campaign
   */
  const runCampaign = async () => {
    if (!canRun || running) return;
    current_dot = null;

    setDisplayedRun({
      version: -1,
      date: new Date(),
      output: {
        eventStructures: [],
        herd: '',
      },
      input: {
        litmusTxt: openLitmuses[selectedLitmus].content,
        catTxt: openCats[selectedCat].content,
        cfgTxt: cfgs[record]
      },
      inputNames: {
        catFileName: selectedCat,
        litmusFileName: selectedLitmus,
        record
      }
    });

    setRunning(true);

    // setTimeout to push state update to top of event queue
    await new Promise((resolve) => setTimeout(resolve, 100));

    jerdIt('', openCats[selectedCat].content, openLitmuses[selectedLitmus].content, cfgs[record], getCatIncludeBase(selectedCat));
    setRunning(false);
  };

  /**
   * Handles changes to config text editor
   * @param {string|undefined} newValue
   */
  const onConfigChange: OnChange = (newValue) => {
    if (newValue !== undefined) {
      setCfgs((prevCfg) => {
        return { ...prevCfg, [record]: newValue };
      });
    }
  };

  /**
   * runs the tests simultaneously
   * @param litmuses - the tests to be ran
   */
  function runMultipleCampaigns(litmuses: string[], setTestState: (test: string, state: TestState) => void) {
    let cancelled = false;
    const cancel = () => {
      cancelled = true;
    }

    const promise = async () => {
      for (let i = 0; i < litmuses.length; i += 20) {
        if (cancelled) {
          break;
        }

        const litmusChunk = litmuses.slice(i, i + 20);

        const promises = litmusChunk.map(async (litmus) => {
          try {
            if (cfgs[record] === undefined || openLitmuses[litmus]?.loading ||
                openLitmuses[litmus]?.error || openCats[selectedCat]?.loading || openCats[selectedCat]?.error) {
              throw new Error('Simulation inputs are unavailable');
            }
            setTestState(litmus, "DOWNLOADING");
            const litmusStr = litmus in openLitmuses && openLitmuses[litmus].content ? openLitmuses[litmus].content : (await fetch_raw(`catalogue/${record}/${litmus}`));
            const catStr = selectedCat in openCats && openCats[selectedCat].content ? openCats[selectedCat].content : (await fetch_raw(`catalogue/${record}/${selectedCat}`));
            setTestState(litmus, "LOADING");

            const result = await jerdAsPromise('', catStr, litmusStr, cfgs[record], getCatIncludeBase(selectedCat));
            const output: string = result.output;

            const passed = output.includes("Ok\n");
            if (cancelled === false) {
              setTestState(litmus, passed ? "PASS" : "FAIL");
            }
          } catch {
            if (cancelled === false) {
              setTestState(litmus, "ERROR");
            }
          }
        });
        await Promise.all(promises);
      }
    }

    return { promise: promise(), cancel };
  }

  function multipleTestsOptions(): string[] {
    const openTests = Object.entries(openLitmuses).map(([fileName]) => fileName);
    const allLitmusOptions = litmus_options?.map(option => option.value) || [];
    return openTests.concat(allLitmusOptions.filter(litmus => !openTests.includes(litmus)));
  }

  async function isFileModifiedFromOriginal(fileName: string, fileContents: string): Promise<boolean> {
    const originalFileContents = await fetch_raw(`catalogue/${record}/${fileName}`);
    return originalFileContents !== fileContents;
  }


  /*************/
  /* RENDERING */
  /*************/

  /**
   * renders the modal popup with the list of available tests
   * @returns jsx to be rendered
   */
  function renderRunAllModal() {
    return (
      <Modal
        modalTitle="Run a test suite"
        showCloseButton={true}
        theme={uiTheme}
        className="large-modal-overlay run-all-modal-overlay"
        data-testid="run-all-modal"
      >
        <div slot="body" className="run-all__modal-body">
          <TestsTable
            litmusOptions={multipleTestsOptions()}
            runMultipleCampaigns={runMultipleCampaigns}
            record={record}
          />
        </div>
        <div slot="trigger">
          <Button
            className="default__action-button"
            size="medium"
            level="secondary"
            theme={uiTheme}
            disabled={running || !canRun}
          >
            <span>
              <span className="u-display-grid u-grid-auto-flow-column u-align-items-center u-gap-1/2">
                <span className="fa-solid fa-layer-group"></span>
                <span className="default__action-button-label">Run all tests</span>
              </span>
            </span>
          </Button>
        </div>
      </Modal>
    );
  }

  const renderNotifications = () => {

    const notifications = () => {
      return interfaceState.notifications.map((notification: INotification) => {
        return <Notification key={notification.id} data={notification} interfaceDispatch={interfaceDispatch} />;
      });
    }

    return (interfaceState.notifications.length) ? (
      <div className="default__notifications u-flex u-flex-column u-gap-1/2">
        {notifications()}
      </div>
    ) : null;
  };

  const renderOutput = () => {
    return <Runs displayedRun={displayedRun}></Runs>
  };

  const renderConfig = () => {
    return (
      <Modal
        modalTitle="Run configuration"
        showCloseButton={true}
        theme={uiTheme}
        className="large-modal-overlay"
        data-testid="config-modal"
      >
        <div
          slot="body"
          className="default__config-modal u-gap-2 u-padding-1"
        >
          <div className="u-display-grid u-grid-auto-flow-column u-align-items-center u-justify-content-end u-gap-1 u-padding-1">
            <span>Config:</span>
            <span>
              <a
                href="https://graphviz.org/documentation/"
                target="_blank"
                rel="noreferrer"
                aria-label="Graphviz documentation"
              >
                See documentation
              </a>
            </span>
          </div>
          <Editor
            height={650}
            width="100%"
            onChange={onConfigChange}
            theme={monacoTheme}
            className="u-font-family-code u-font-size-80%"
            value={cfgs[record]}
          />
        </div>
        <div slot="trigger">
          <Button
            className="default__action-button"
            size="medium"
            level="secondary"
            theme={uiTheme}
            leadingIcon="default"
          >
            <span
              slot="leading-icon"
              className="default__action-button-icon fa-solid fa-wrench"
            ></span>
            <span className="default__action-button-label">Configuration</span>
          </Button>
        </div>
      </Modal>
    );
  };

  const visibleCatOptions = getVisibleCatOptions(cat_options ?? []);
  const availableCatOptions = visibleCatOptions.filter((option) => !openCats[option.value]);

  return (
    <section className="default">

      {renderNotifications()}

      <div className="default__input default__workbench dark:u-bg-color-page">
        <div
          id="history"
          className={`default__history ${interfaceState.isHistoryVisible ? "is-visible" : null
            } u-bg-color-surface-soft dark:u-bg-color-overlay-dark`}
          tabIndex={interfaceState.isHistoryVisible ? 1 : -1}
          aria-expanded={interfaceState.isHistoryVisible}
          aria-hidden={!interfaceState.isHistoryVisible}
        >
          <History
            setDisplayedRun={setDisplayedRun}
            setOpenCats={setOpenCats}
            setOpenLitmuses={setOpenLitmuses}
            changeRecord={changeRecord}
            setSelectedCat={setSelectedCat}
            setSelectedLitmus={setSelectedLitmus}
            isFileModifiedFromOriginal={isFileModifiedFromOriginal}
            history={historyState}
            historyDispatch={historyDispatch}
            interfaceDispatch={interfaceDispatch}
            interfaceState={interfaceState}
          />
        </div>
        <div className="default__workbench-inner">
          <div className="default__workbench-heading">
            <div>
              <span className="herd-eyebrow">Simulation workbench</span>
              <h2>Build and run a memory model test</h2>
              <p>Choose an architecture, edit the test and model, then run the current simulation.</p>
            </div>
            <div className="default__workbench-status" aria-label="Workbench status">
              <span className="default__status-dot" aria-hidden="true"></span>
              {isLoading ? 'Loading catalogue' : canRun ? 'Ready to simulate' : 'Input unavailable'}
            </div>
          </div>

          <div className="default__toolbar" aria-label="Simulation controls">
            <div className="default__record-control">
              <label className="default__control-label">Architecture</label>
              <Select
                data-testid="select-record"
                items={records}
                selectChangeHandler={({ value }) => changeRecord(value, {
                  historyMethod: "push",
                  shouldSyncUrl: true,
                })}
                size="default"
                selected={record}
                level="secondary"
                theme={uiTheme}
                srLabel="Select an architecture"
              />
            </div>
            <div className="default__toolbar-actions">
              {renderConfig()}
              {renderRunAllModal()}
              <Button
                id="runSingleTestButton"
                className="default__action-button default__run-button"
                size="default"
                level="primary"
                theme={uiTheme}
                onClick={runCampaign}
                disabled={running || !canRun}
              >
                <span className="u-display-grid u-grid-auto-flow-column u-align-items-center u-gap-1/2">
                  <span className="fa-solid fa-play"></span> {running ? 'Running…' : 'Run simulation'}
                </span>
              </Button>
            </div>
          </div>

          <div className="default__editors u-flex u-flex-column lg:u-flex-row u-align-items-stretch">

            {/* Test */}
            <div className="editor-wrapper u-flex u-flex-column u-align-items-stretch">
              <EditorView
                title="Litmus test"
                description="Define the concurrent program and expected outcome."
                record={record}
                fileOptions={litmus_options?.filter((option) => { return !openLitmuses[option.value]; })}
                fileTypes=".litmus"
                openFiles={openLitmuses}
                setOpenFiles={setOpenLitmuses}
                selectedFile={selectedLitmus}
                setSelectedFile={setSelectedLitmus}
                localStorageKey="openLitmuses"
                handleError={handleError}
                language='litmus'
                disabled={isLoading}
                displayFileOptions={litmus_options ? litmus_options.length > 1 : false}
              />
            </div>


            {/* Model */}
            <div className="editor-wrapper u-flex u-flex-column u-align-items-stretch">
              <EditorView
                title="Memory model"
                description="Select or edit the model used to evaluate the test."
                record={record}
                fileOptions={availableCatOptions}
                fileTypes=".cat"
                openFiles={openCats}
                setOpenFiles={setOpenCats}
                selectedFile={selectedCat}
                setSelectedFile={setSelectedCat}
                localStorageKey="openCats"
                handleError={handleError}
                language='cat'
                disabled={isLoading}
                displayFileOptions={visibleCatOptions.length > 1 || availableCatOptions.length > 0}
              />
            </div>

          </div>
        </div>
      </div>
      <section id="testOutput" className="default__output" aria-labelledby="results-title">
        <div className="default__section-heading">
          <div>
            <span className="herd-eyebrow">Results</span>
            <h2 id="results-title">Simulation output</h2>
            <p>Review Herd output and generated architecturally allowed executions for the current run.</p>
          </div>
          {displayedRun ? <span className="default__result-badge"><span className="fa-solid fa-check"></span> Run available</span> : null}
        </div>
        {displayedRun ? renderOutput() : (
          <div className="default__empty-results">
            <span className="default__empty-results-icon fa-solid fa-diagram-project" aria-hidden="true"></span>
            <div>
              <h3>Your results will appear here</h3>
              <p>Run the selected litmus test to inspect the textual result and generated execution graphs.</p>
            </div>
          </div>
        )}
      </section>
    </section>
  );
}

export default Default;
