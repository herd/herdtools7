import { INTERFACE_ACTIONS, INotification } from '../types/interface';

/**
 * Update the interface state
 */
export function interfaceReducer(state: any, update: any) {
  if (update.type === INTERFACE_ACTIONS.UPDATE_HISTORY_VISIBILITY) {
    return {
      ...state,
      isHistoryVisible: update.value,
    }
  }

  if (update.type === INTERFACE_ACTIONS.ADD_NOTIFICATION) {
    return {
      ...state,
      notifications: [...state.notifications, update.notification],
    }
  }

  if (update.type === INTERFACE_ACTIONS.DELETE_NOTIFICATION) {
    return {
      ...state,
      notifications: state.notifications.filter((notification: INotification) => { return notification.id !== update.id })
    }
  }
}
