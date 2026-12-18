import { createContext } from 'react';

import { InterfaceState } from '../types/interface';

export const interfaceState = {
  isHistoryVisible: false,
  notifications: [],
};

export const InterfaceContext = createContext<InterfaceState>(interfaceState);
export const InterfaceDispatchContext = createContext<any>(null);
