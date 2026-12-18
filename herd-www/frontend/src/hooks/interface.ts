import { useContext } from 'react';

import { InterfaceContext, InterfaceDispatchContext } from '../context/interface';

export function useInterface() {
  return useContext(InterfaceContext);
}

export function useInterfaceDispatch() {
  return useContext(InterfaceDispatchContext);
}
