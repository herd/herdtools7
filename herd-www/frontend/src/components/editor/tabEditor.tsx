import { TabCloseEvent, TabSelectEvent, HorizontalTab } from '../../ui/types';
import { HorizontalTabs } from '@herd/ui';
import { Editor } from '@monaco-editor/react';
import { Dispatch, SetStateAction } from 'react';

import { useTheme } from '../../providers/theme';
import { onTabClose, openFiles } from '../../views/default/types';
// import { CatLinkProvider, catLanguage } from '../../utils/cat.language';

import './styles.scss';

/**
 * Types of proprties passed into TabEditor
 */
type TabEditorProps = {
  selectedRecord: string
  openFiles: openFiles,
  selectedFile: string,
  setSelectedFile: Dispatch<SetStateAction<string>>,
  onFileChange: (text: string, fileName: string) => void,
  onTabClose: onTabClose,
  language: string,
  hasFileSelector: boolean
}

function TabEditor({ selectedRecord, openFiles, selectedFile, setSelectedFile, onFileChange, onTabClose, language, hasFileSelector }: TabEditorProps) {
  const { uiTheme, monacoTheme } = useTheme();

  /**
   * Handles changing between tabs when tabs are selected
   * @param {TabSelectEvent}  evt   Select event for a currently open tab
   */
  function handleTabSelectCat(evt: TabSelectEvent) {
    setSelectedFile(evt.id);
  }

  /**
   * Handles the closing of a tab
   * @param {TabCloseEvent}   evt   The dispatched event
   */
  function handleTabClose(evt: TabCloseEvent) {
    onTabClose(evt.id);
  }

  /**
   * Generates a list of tab objects from the files that we currently have open
   * @returns List of HorizontalTab objects from the currently open files
   */
  function tabsFromOpenCats() {
    return Object.entries(openFiles).map(([fileName, file]) => {
      const tab: HorizontalTab = {
        id: fileName,
        label: fileName,
        dismissible: (hasFileSelector === true || file.readOnly === true) && Object.entries(openFiles).length > 1,
        attributes: {} };
      const style: { [key: string]: string } = {};
      if (file.modified) {
        tab.label = `${fileName}*`;
        style.fontStyle = 'italic';
      }
      if (fileName === selectedFile) {
        style.fontWeight = 'bold';
      }
      tab.attributes = { style };
      if (file.readOnly === true) {
        tab.icon = "fa-regular fa-lock";
      }
      return tab;
    });
  }

  return (
    <HorizontalTabs
      activeTab={selectedFile}
      tabCloseHandler={handleTabClose}
      tabSelectHandler={handleTabSelectCat}
      className='open-default-dropdown'
      data={tabsFromOpenCats()}
      theme={uiTheme}
    >
      {
        Object.entries(openFiles).map(([fileName, { content, error }]) => {
          return (
            <div key={selectedRecord + fileName} slot="content" data-id={fileName}>
              {error ? <p role="alert">{error}</p> : <Editor
                height={350}
                onChange={(text) => text ? onFileChange(text, fileName) : undefined}
                theme={monacoTheme}
                className="u-font-size-80%"
                value={content}
                language={language}
                options={
                  {
                    automaticLayout: true,
                    minimap: { enabled: false },
                    scrollbar: { alwaysConsumeMouseWheel: false },
                    wordWrap: 'on',
                    wrappingStrategy: 'advanced',
                    links: true,
                    readOnly: openFiles[selectedFile].readOnly,
                    readOnlyMessage: { value: "Included files are read-only" },
                    bracketPairColorization: {
                      enabled: true,
                      independentColorPoolPerBracketType: false
                    },
                  }
                }
              />}
            </div>
          )
        })
      }
    </HorizontalTabs>
  )
}

export default TabEditor
