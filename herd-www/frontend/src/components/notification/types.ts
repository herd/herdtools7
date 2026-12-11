import { INotification } from '../../types/interface';

export type NotificationComponent = {
  data: INotification,
  interfaceDispatch: any,
  dismiss?: NotificationComponentDismissOptions,
}

export type NotificationComponentDismissOptions = {
  enabled: boolean,
  timeout: number,
}
