import {
  FileSelectCustomEvent,
  DropdownItem,
  DropdownChangeEvent,
  FileSelectEvent,
} from '../ui/types';
import {
  Button,
  Dropdown,
  FileSelect,
} from '@herd/ui';
import { SetStateAction, useEffect, useRef } from 'react';

import { useTheme } from '../providers/theme';
import { fetch_raw } from '../services/herd';
import { openFiles } from '../views/default/types';
import { resolveWeblibInclude } from '../utils/catIncludes';
import { download, upload } from '../utils/files';
import { LocalStorage } from '../utils/localstorage';

import TabEditor from './editor/tabEditor';
import '../utils/loadMonaco';
import { CatLinkProvider } from '../utils/cat.language';

import './editorView.scss';

/**
 * Types of proprties passed into TabEditor
 */
type EditorViewProps = {
  title: string;
  description: string;
  record: string;
  fileOptions: Array<{ text: string, value: string }> | undefined;
  fileTypes: string;
  openFiles: openFiles;
  setOpenFiles: (value: SetStateAction<openFiles>) => void;
  selectedFile: string;
  setSelectedFile: (file: SetStateAction<string>) => void;
  localStorageKey: string;
  handleError: (err: string) => void;
  disabled: boolean;
  language: "litmus" | "cat";
  displayFileOptions: boolean;
};

function EditorView({
  title,
  description,
  record,
  fileOptions,
  fileTypes,
  openFiles,
  setOpenFiles,
  selectedFile,
  setSelectedFile,
  localStorageKey,
  handleError,
  language,
  disabled,
  displayFileOptions
}: EditorViewProps) {
  const { uiTheme } = useTheme();
  const fileLoadGeneration = useRef(0);

  useEffect(() => () => {
    // Downloads from an earlier record must not update this editor.
    fileLoadGeneration.current += 1;
  }, [record]);

  /**
   * Function to handle closing a tab
   * @param setOpenFiles Function to update state of openFiles
   * @param setSelectedFile Function to update state of selectedFile
   * @param selectedFile Current selected file (the one that is being closed)
   */
  function closeTab(
    setOpenFiles: {
      (value: SetStateAction<openFiles>): void;
    },
    setSelectedFile: { (value: SetStateAction<string>): void },
    closeFile: string,
    localStorageKey: string,
    selectedFile: string
  ) {
    const files = Object.entries(openFiles);
    const index = files.map((file) => file[0]).indexOf(closeFile);

    setOpenFiles((oldOpenFiles: openFiles) => {
      if (Object.keys(oldOpenFiles).length <= 1) {
        return oldOpenFiles;
      }

      const oldFiles = Object.entries(oldOpenFiles);

      const updatedTabs = Object.fromEntries(
        oldFiles.filter((data) => data[0] !== closeFile)
      );
      LocalStorage.setItem(localStorageKey, JSON.stringify(updatedTabs));

      return updatedTabs;
    });

    if (closeFile === selectedFile) {
      if (index == 0) {
        setSelectedFile(files[index + 1][0]);
      } else {
        setSelectedFile(files[index - 1][0]);
      }
    }
  }

  /**
   * Handler for a file being selected in the file selector
   * @param {FileSelectCustomEvent<FileSelectEvent>} event
   */
  async function fileUploadHandler(
    event: FileSelectCustomEvent<FileSelectEvent>
  ) {
    const files = event.detail.files;
    if (files === undefined) {
      return;
    }
    const generation = fileLoadGeneration.current;
    const uploadedTxt = await upload(files[0]);
    if (generation !== fileLoadGeneration.current) return;
    if (uploadedTxt === '' || uploadedTxt == null) {
      return;
    }
    const newFile: openFiles = {};
    newFile[files[0]['name']] = { content: uploadedTxt, modified: false, loading: false, modifiedFromOriginal: false, readOnly: false };
    setOpenFiles((files: openFiles) => ({ ...files, ...newFile }));
    LocalStorage.setItem(
      localStorageKey,
      JSON.stringify({ ...openFiles, ...newFile })
    );
    setSelectedFile(files[0]['name']);
  }

  const onFileUpdate = (newValue: string, fileName: string) => {
    // Don't allow edits through while the file is loading
    if (newValue !== undefined && openFiles[fileName].loading === false && openFiles[fileName].readOnly === false && newValue != "Loading") {
      const newFile: openFiles = {};
      newFile[fileName] = { content: newValue, modified: true, loading: false, modifiedFromOriginal: true, readOnly: openFiles[fileName].readOnly };
      setOpenFiles((oldFiles: openFiles) => ({ ...oldFiles, ...newFile }));
      LocalStorage.setItem(
        localStorageKey,
        JSON.stringify({ ...openFiles, ...newFile })
      );
    }
  };

  /**
   * Handler for change in file selector
   * @param  {DropdownChangeEvent} event
   */
  function fileChangeHandler(event: DropdownChangeEvent) {
    downloadAndOpenFile(event.value as string, false, false);
  }

  function downloadAndOpenFile(fileName: string, readOnly: boolean, webLib: boolean) {
    const generation = fileLoadGeneration.current;
    const placeholderOpenFiles: openFiles = {};
    placeholderOpenFiles[fileName] = { content: "Loading", modified: false, loading: true, modifiedFromOriginal: false, readOnly };
    setOpenFiles((oldFiles: openFiles) => ({ ...oldFiles, ...placeholderOpenFiles }));
    setSelectedFile(fileName);

    const url = webLib ? `weblib/${fileName}` : `catalogue/${record}/${fileName}`;
    // Fetch file and update editor
    fetch_raw(url)
      .then((newFileTxt) => {
        if (generation !== fileLoadGeneration.current) return;
        const newFile: openFiles = {};
        newFile[fileName] = { content: newFileTxt, modified: false, loading: false, modifiedFromOriginal: false, readOnly };
        setOpenFiles((oldFiles: openFiles) => {
          if (!(fileName in oldFiles)) return oldFiles;
          LocalStorage.setItem(
            localStorageKey,
            JSON.stringify({ ...oldFiles, ...newFile })
          );
          return { ...oldFiles, ...newFile };
        });

      })
      .catch((error: unknown) => {
        if (generation !== fileLoadGeneration.current) return;
        const message = `Failed to load file ${fileName}${error instanceof Error ? `: ${error.message}` : ''}`;
        setOpenFiles((oldFiles) => {
          if (!(fileName in oldFiles)) return oldFiles;
          return {
            ...oldFiles,
            [fileName]: { ...oldFiles[fileName], content: '', loading: false, error: message },
          };
        });
        handleError(message);
      });

  }

  /**
   * Handles reloading all currently open files in a particular editor.
   */
  function fileResetHandler() {
    const generation = fileLoadGeneration.current;
    const fileToReset = selectedFile;
    fetch_raw(`catalogue/${record}/${fileToReset}`)
      .then((reloadedFileTxt) => {
        if (generation !== fileLoadGeneration.current) return;

        setOpenFiles((oldFiles: openFiles) => {
          if (!(fileToReset in oldFiles)) return oldFiles;
          const resetFiles: openFiles = {};
          resetFiles[fileToReset] = { content: reloadedFileTxt, modified: false, loading: false, modifiedFromOriginal: false, readOnly: oldFiles[fileToReset].readOnly };
          const newFiles = { ...oldFiles, ...resetFiles };
          LocalStorage.setItem(
            localStorageKey,
            JSON.stringify(newFiles)
          );
          return newFiles;
        })

      })
      .catch((error: unknown) => {
        if (generation !== fileLoadGeneration.current) return;
        handleError(`Failed to reload file ${fileToReset}${error instanceof Error ? `: ${error.message}` : ''}`);
      });
  }

  const filterFileOptions = (fileOptions: DropdownItem[]): DropdownItem[] => {
    return fileOptions.length > 0 ? fileOptions : [{
      disabled: true,
      text: "No additional files available",
      type: "action",
      value: "none"
    }]
  }

  const openIncludeFile = (includeFileName: string) => {
    downloadAndOpenFile(resolveWeblibInclude(selectedFile, includeFileName), true, true);
  }

  useEffect(() => {
    LocalStorage.onQuotaExceeded(() => {
      handleError("localStorage quota exceeded. Clear run history or close editor tabs to free space.");
    });
  }, []);

  useEffect(() => {
    if (language === "cat") {
      CatLinkProvider.setLinkOpener(openIncludeFile);
    }
  }, [language, selectedFile]);

  return (
    <div className="editor-view-shell">
      <div className="editor-view u-flex u-flex-column u-height-100%" data-testid={`${language}-editor`}>
        <div className="editor-view__heading">
          <div>
            <span className="editor-view__eyebrow">{language === 'litmus' ? 'Test input' : 'Model input'}</span>
            <h3>{title}</h3>
            <p>{description}</p>
          </div>
          <span className={`editor-view__icon fa-solid ${language === 'litmus' ? 'fa-flask' : 'fa-cubes'}`} aria-hidden="true"></span>
        </div>
        <div className="editor-view__toolbar u-flex u-align-items-center u-justify-content-between u-gap-1">
          <div className="u-flex u-align-items-center u-gap-1/2">
            {displayFileOptions ? <Dropdown
              data-testid="select-file"
              className="file-select"
              size="medium"
              level="secondary"
              theme={uiTheme}
              data={filterFileOptions((fileOptions || []) as DropdownItem[])}
              dropdownChangeHandler={fileChangeHandler}
            >
              <span slot="label">Open File</span>
            </Dropdown> : <></>}
          </div>
          <Button
            data-testid="reset-button"
            size="medium"
            level="secondary"
            theme={uiTheme}
            onClick={fileResetHandler}
            // disabled if not modified and if not in file list (there's no way of getting file to reset to)
            disabled={!openFiles[selectedFile]?.modifiedFromOriginal}
          >
            <span>
              <span className="u-flex u-gap-1/2">
                <span className="fa-solid fa-undo"></span> Reset
              </span>
            </span>
          </Button>
        </div>
        <div
          className="editor-view__canvas"
        >
          <TabEditor
            selectedRecord={record}
            openFiles={openFiles}
            selectedFile={selectedFile}
            setSelectedFile={setSelectedFile}
            onFileChange={onFileUpdate}
            onTabClose={(id: string) => {
              closeTab(
                setOpenFiles,
                setSelectedFile,
                id,
                localStorageKey,
                selectedFile
              );
            }}
            language={language}
            hasFileSelector={displayFileOptions}
          />
        </div>
        <div className="editor-view__file-actions u-flex u-gap-1 u-align-items-stretch">
          <FileSelect
            data-testid="upload-file"
            multiple={false}
            onFileSelect={fileUploadHandler}
            accept={fileTypes}
            theme={uiTheme}
          />
          <Button
            text="Download"
            disabled={!openFiles[selectedFile] || openFiles[selectedFile].loading || Boolean(openFiles[selectedFile].error)}
            data-testid="download-file"
            level="secondary"
            theme={uiTheme}
            onClick={() => download(selectedFile, openFiles[selectedFile].content)}
            size="default"
            className="button-fullheight u-flex u-flex-column u-justify-content-stretch u-align-items-stretch"
          />
        </div>
      </div>
      {disabled ? <div className="editor-view__loading" aria-label="Editor is loading"></div> : null}
    </div>
  );
}

export default EditorView;
