import * as monaco from 'monaco-editor';

import 'monaco-editor/features/iPadShowKeyboard/register';

import editorWorker from 'monaco-editor/editor/editor.worker?worker'

import {loader} from '@monaco-editor/react';

import { CatLinkProvider, catLanguage } from './cat.language';

self.MonacoEnvironment = {
  getWorker() {
    return new editorWorker();
  }
};

loader.config({monaco});

loader.init().then((monaco) => {
  monaco.languages.register({ id: "cat" });
  monaco.languages.setMonarchTokensProvider("cat", catLanguage);
  monaco.languages.registerLinkProvider("cat", new CatLinkProvider());
});
