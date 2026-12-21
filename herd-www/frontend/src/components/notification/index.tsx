import { Alert } from '@herd/ui';
import { useEffect, type ReactElement } from 'react';

import { INTERFACE_ACTIONS, NOTIFICATIONS_TYPE } from '../../types/interface';

import { NotificationComponent, NotificationComponentDismissOptions } from './types';

import './styles.scss';

export const defaultDismissOptions: NotificationComponentDismissOptions = {
  enabled: true,
  timeout: 5000,
}

export const defaultErrorDismissOptions: NotificationComponentDismissOptions = {
  enabled: false,
  timeout: 60000,
}

function Notification({ data, interfaceDispatch, dismiss = data.type === NOTIFICATIONS_TYPE.ERROR ? defaultErrorDismissOptions : defaultDismissOptions }: NotificationComponent): ReactElement {
  useEffect(() => {
    if (!dismiss.enabled) {
      return;
    }

    const timeout = window.setTimeout(() => {
      interfaceDispatch({ type: INTERFACE_ACTIONS.DELETE_NOTIFICATION, id: data.id });
    }, dismiss.timeout);

    return () => window.clearTimeout(timeout);
  }, [data.id, dismiss.enabled, dismiss.timeout, interfaceDispatch]);

  function onNotificationClose() {
    interfaceDispatch({ type: INTERFACE_ACTIONS.DELETE_NOTIFICATION, id: data.id });
  }

  return (
    <Alert
      className="notification"
      level={data.type === NOTIFICATIONS_TYPE.ERROR ? 'danger' : undefined}
      visible={true}
      hasCloseButton={true}
      isImportant={data.type === NOTIFICATIONS_TYPE.ERROR}
      visibleChangeHandler={({ visible }) => {
        if (!visible) {
          onNotificationClose();
        }
      }}
    >
      <span className="notification__body">{data.message}</span>
    </Alert>
  )
}

export default Notification
