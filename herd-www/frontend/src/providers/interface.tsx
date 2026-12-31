import { useReducer } from 'react';

import { interfaceState, InterfaceContext, InterfaceDispatchContext } from '../context/interface';
import { interfaceReducer } from '../reducers/interface';

export function InterfaceProvider({ children }: any) {
  const [settings, dispatch] = useReducer(interfaceReducer, interfaceState);

  return (
    <InterfaceContext.Provider value={settings}>
      <InterfaceDispatchContext.Provider value={dispatch}>
        {children}
      </InterfaceDispatchContext.Provider>
    </InterfaceContext.Provider>
  );
}
