import { act, fireEvent, render } from '@testing-library/react';
import { beforeEach, expect, it, vi } from 'vitest';
import Notification from '..';
import { INTERFACE_ACTIONS, NOTIFICATIONS_TYPE } from '../../../types/interface';

const error = { id: 'simulation-error', message: 'Invalid memory model', type: NOTIFICATIONS_TYPE.ERROR };

beforeEach(() => {
  vi.useFakeTimers();
});

it('keeps errors visible until the user dismisses them', () => {
  const dispatch = vi.fn();
  const view = render(<Notification data={error} interfaceDispatch={dispatch} />);

  act(() => vi.advanceTimersByTime(60000));

  expect(dispatch).not.toHaveBeenCalled();
  expect(view.getByRole('alert').textContent).toContain(error.message);
  fireEvent.click(view.getByRole('button', { name: 'Dismiss notification' }));
  expect(dispatch).toHaveBeenCalledExactlyOnceWith({ type: INTERFACE_ACTIONS.DELETE_NOTIFICATION, id: error.id });
});

it.each([NOTIFICATIONS_TYPE.INFO, NOTIFICATIONS_TYPE.WARNING])('automatically dismisses %s notifications', type => {
  const dispatch = vi.fn();
  render(<Notification data={{ ...error, type }} interfaceDispatch={dispatch} />);

  act(() => vi.advanceTimersByTime(5000));

  expect(dispatch).toHaveBeenCalledExactlyOnceWith({ type: INTERFACE_ACTIONS.DELETE_NOTIFICATION, id: error.id });
});

it('honors an explicit automatic dismissal for an error', () => {
  const dispatch = vi.fn();
  render(<Notification data={error} interfaceDispatch={dispatch} dismiss={{ enabled: true, timeout: 1000 }} />);

  act(() => vi.advanceTimersByTime(1000));

  expect(dispatch).toHaveBeenCalledExactlyOnceWith({ type: INTERFACE_ACTIONS.DELETE_NOTIFICATION, id: error.id });
});
