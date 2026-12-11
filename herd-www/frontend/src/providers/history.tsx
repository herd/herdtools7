import { useReducer } from 'react';

import { historyState, HistoryContext, HistoryDispatchContext } from '../context/history';
import { historyReducer } from '../reducers/history';

export function HistoryProvider({ children }: any) {
  const [history, dispatch] = useReducer(historyReducer, historyState);

  return (
    <HistoryContext.Provider value={history}>
      <HistoryDispatchContext.Provider value={dispatch}>
        {children}
      </HistoryDispatchContext.Provider>
    </HistoryContext.Provider>
  );
}
