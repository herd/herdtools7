import React from 'react';
import ReactDOM from 'react-dom/client';

import '@herd/ui/styles';

import App from './layouts/app';
import { initializeTheme } from '@herd/site';

import './styles/theme.scss';
import './index.scss';

initializeTheme();

ReactDOM.createRoot(document.getElementById('root') as HTMLElement).render(
  <React.StrictMode>
    <App />
  </React.StrictMode>
)
