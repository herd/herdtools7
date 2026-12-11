import { createContext } from 'react';

import { loadHistory } from '../services/history';
import { HistoryState } from '../types/history';

export const historyState: HistoryState = loadHistory();

export const HistoryContext = createContext<HistoryState>(historyState);
export const HistoryDispatchContext = createContext<any>(null);
