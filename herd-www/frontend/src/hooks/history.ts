import { useContext } from 'react';

import { HistoryContext, HistoryDispatchContext } from '../context/history';

export function useHistory() {
  return useContext(HistoryContext);
}

export function useHistoryDispatch() {
  return useContext(HistoryDispatchContext);
}
