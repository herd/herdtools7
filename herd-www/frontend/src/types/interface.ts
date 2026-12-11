export type InterfaceState = {
  isHistoryVisible: boolean,
  notifications: INotification[],
}

export type INotification = {
  id: string,
  message: string,
  type: NOTIFICATIONS_TYPE,
}

export enum NOTIFICATIONS_TYPE {
  ERROR = 'ERROR',
  INFO = 'INFO',
  WARNING = 'WARNING',
}

export enum INTERFACE_ACTIONS {
  ADD_NOTIFICATION = 'ADD_NOTIFICATION',
  DELETE_NOTIFICATION = 'DELETE_NOTIFICATION',
  UPDATE_HISTORY_VISIBILITY = 'UPDATE_HISTORY_VISIBILITY'
}
