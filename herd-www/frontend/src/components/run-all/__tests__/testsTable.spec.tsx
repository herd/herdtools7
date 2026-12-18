import { fireEvent, render, waitFor } from '@testing-library/react';
import type { ChangeEvent, ReactNode } from 'react';
import { beforeEach, describe, expect, it, vi } from 'vitest';

import TestsTable from '../testsTable';

const herdMocks = vi.hoisted(() => ({
  fetch_raw: vi.fn(),
}));

vi.mock('../../../services/herd', () => herdMocks);
vi.mock('@herd/ui', () => ({
  Button: ({
    children,
    disabled,
    onClick,
    'data-testid': dataTestId,
  }: {
    children?: ReactNode;
    disabled?: boolean;
    onClick?: () => void;
    'data-testid'?: string;
  }) => (
    <button
      data-testid={dataTestId}
      disabled={disabled}
      onClick={onClick}
      type="button"
    >
      {children}
    </button>
  ),
  Checkbox: ({
    checked,
    checkToggleHandler,
    name,
    srLabel,
  }: {
    checked?: boolean;
    checkToggleHandler?: (event: { evt: Event; checked: boolean }) => void;
    name?: string;
    srLabel?: string;
  }) => (
    <input
      aria-label={srLabel}
      checked={checked}
      name={name}
      onChange={(event: ChangeEvent<HTMLInputElement>) => {
        checkToggleHandler?.({ evt: event.nativeEvent, checked: event.target.checked });
      }}
      type="checkbox"
    />
  ),
  Loader: () => <span>Loading</span>,
  Progress: ({ max, srLabel, value }: { max?: number; srLabel?: string; value?: number }) => (
    <progress aria-label={srLabel} max={max} value={value} />
  ),
  Tooltip: ({
    alignment,
    className,
    iconVariant,
    openOnHover,
    srLabel,
    text,
  }: {
    alignment?: string;
    className?: string;
    iconVariant?: string;
    openOnHover?: boolean;
    srLabel?: string;
    text?: string;
  }) => (
    <button
      aria-label={srLabel}
      className={className}
      data-alignment={alignment}
      data-icon-variant={iconVariant}
      data-open-on-hover={openOnHover}
      data-tooltip-text={text}
      type="button"
    >
      ?
    </button>
  ),
}));

describe('TestsTable', () => {
  beforeEach(() => {
    herdMocks.fetch_raw.mockResolvedValue('');
  });

  it('uses explicit columns and tooltip help for forbidden tests', async () => {
    const { container, getByRole, getByText } = render(
      <TestsTable
        litmusOptions={['tests/MP.litmus']}
        record="aarch64"
        runMultipleCampaigns={vi.fn()}
      />,
    );

    await waitFor(() => {
      expect(herdMocks.fetch_raw).toHaveBeenCalledWith('catalogue/aarch64/tests/kinds.txt');
    });

    expect(container.querySelector('.run-all__guidance')).toBeNull();
    expect(getByRole('columnheader', { name: 'Test' })).toBeTruthy();
    expect(getByRole('columnheader', { name: 'Forbidden' })).toBeTruthy();
    expect(getByRole('columnheader', { name: 'Result' })).toBeTruthy();
    expect(getByRole('checkbox', { name: 'Mark tests/MP.litmus as forbidden' })).toBeTruthy();
    expect(getByText('NOT RUN').closest('td')?.classList.contains('run-all__result--not-run')).toBe(true);

    const tooltipTrigger = getByRole('button', {
      name: 'More information about forbidden tests',
    });
    const tooltip = container.querySelector<HTMLElement>('.run-all__forbidden-tooltip');

    expect(tooltipTrigger.textContent).toBe('?');
    expect(tooltip).toBeTruthy();
    expect(tooltip?.dataset.alignment).toBe('end');
    expect(tooltip?.dataset.iconVariant).toBe('secondary');
    expect(tooltip?.dataset.openOnHover).toBe('true');
    expect(tooltip?.dataset.tooltipText).toContain('All tests run');
    expect(container.querySelector('.run-all__table-scroll')?.contains(tooltip)).toBe(false);
  });

  it('restores catalogue forbidden defaults when reset', async () => {
    herdMocks.fetch_raw.mockResolvedValue('MP Forbidden\nSB Allowed');
    const { getByLabelText, getByRole } = render(
      <TestsTable
        litmusOptions={['tests/MP.litmus', 'tests/SB.litmus']}
        record="aarch64"
        runMultipleCampaigns={vi.fn()}
      />,
    );
    const mpCheckbox = getByLabelText('Mark tests/MP.litmus as forbidden');
    const sbCheckbox = getByLabelText('Mark tests/SB.litmus as forbidden');

    await waitFor(() => {
      expect(mpCheckbox).toHaveProperty('checked', true);
    });

    fireEvent.click(mpCheckbox);
    fireEvent.click(sbCheckbox);
    expect(mpCheckbox).toHaveProperty('checked', false);
    expect(sbCheckbox).toHaveProperty('checked', true);

    fireEvent.click(getByRole('button', { name: 'Reset' }));

    expect(mpCheckbox).toHaveProperty('checked', true);
    expect(sbCheckbox).toHaveProperty('checked', false);
  });

  it('runs the full list when a test is marked as forbidden', async () => {
    const runMultipleCampaigns = vi.fn(() => ({
      cancel: vi.fn(),
      promise: Promise.resolve(),
    }));
    const litmusOptions = ['tests/MP.litmus', 'tests/SB.litmus'];
    const { getByLabelText, getByTestId } = render(
      <TestsTable
        litmusOptions={litmusOptions}
        record="aarch64"
        runMultipleCampaigns={runMultipleCampaigns}
      />,
    );

    fireEvent.click(getByLabelText('Mark tests/MP.litmus as forbidden'));
    fireEvent.click(getByTestId('run-all-run-button'));

    await waitFor(() => {
      expect(runMultipleCampaigns).toHaveBeenCalledWith(
        litmusOptions,
        expect.any(Function),
      );
    });
  });

  it('marks active tests as not run without removing completed results when cancelled', async () => {
    const cancel = vi.fn();
    const runMultipleCampaigns = vi.fn(
      (_tests: string[], setTestState: (test: string, state: string) => void) => {
        setTestState('tests/MP.litmus', 'DOWNLOADING');
        setTestState('tests/LB.litmus', 'LOADING');
        setTestState('tests/SB.litmus', 'PASS');
        return {
          cancel,
          promise: new Promise<void>(() => undefined),
        };
      },
    );
    const { getAllByText, getByTestId, getByText, queryByText } = render(
      <TestsTable
        litmusOptions={['tests/MP.litmus', 'tests/LB.litmus', 'tests/SB.litmus']}
        record="aarch64"
        runMultipleCampaigns={runMultipleCampaigns}
      />,
    );

    fireEvent.click(getByTestId('run-all-run-button'));

    await waitFor(() => {
      expect(getAllByText('Loading')).toHaveLength(2);
      expect(getByText('PASS')).toBeTruthy();
    });

    fireEvent.click(getByTestId('run-all-cancel-button'));

    await waitFor(() => {
      expect(queryByText('Loading')).toBeNull();
      expect(getByText('PASS')).toBeTruthy();
      expect(getAllByText('NOT RUN')).toHaveLength(2);
    });
    expect(getAllByText('NOT RUN').every((result) => (
      result.classList.contains('run-all__result--not-run')
    ))).toBe(true);
    expect(cancel).toHaveBeenCalledOnce();
  });

  it('inverts the verdict for catalogue-defined forbidden tests', async () => {
    herdMocks.fetch_raw.mockResolvedValue('MP Forbidden');
    const runMultipleCampaigns = vi.fn(
      (_tests: string[], setTestState: (test: string, state: string) => void) => {
        setTestState('tests/MP.litmus', 'PASS');
        return { cancel: vi.fn(), promise: Promise.resolve() };
      },
    );
    const { getByLabelText, getByTestId, getByText } = render(
      <TestsTable
        litmusOptions={['tests/MP.litmus']}
        record="aarch64"
        runMultipleCampaigns={runMultipleCampaigns}
      />,
    );

    await waitFor(() => {
      expect(getByLabelText('Mark tests/MP.litmus as forbidden')).toHaveProperty('checked', true);
    });

    fireEvent.click(getByTestId('run-all-run-button'));

    await waitFor(() => {
      expect(getByText('FAIL').closest('td')?.classList.contains('run-all__result--fail')).toBe(true);
      expect(getByText('Completed:').textContent).toBe('Completed: 1/1');
      expect(getByText('Passed:').textContent).toBe('Passed: 0');
      expect(getByText('Failed:').textContent).toBe('Failed: 1');
    });
  });

  it('keeps simulator errors failed when forbidden is toggled', async () => {
    const runMultipleCampaigns = vi.fn(
      (_tests: string[], setTestState: (test: string, state: string) => void) => {
        setTestState('tests/MP.litmus', 'ERROR');
        return { cancel: vi.fn(), promise: Promise.resolve() };
      },
    );
    const { getByLabelText, getByTestId, getByText } = render(
      <TestsTable
        litmusOptions={['tests/MP.litmus']}
        record="aarch64"
        runMultipleCampaigns={runMultipleCampaigns}
      />,
    );

    fireEvent.click(getByTestId('run-all-run-button'));

    await waitFor(() => {
      expect(getByText('ERROR').closest('td')?.classList.contains('run-all__result--fail')).toBe(true);
      expect(getByText('Completed:').textContent).toBe('Completed: 1/1');
      expect(getByText('Passed:').textContent).toBe('Passed: 0');
      expect(getByText('Failed:').textContent).toBe('Failed: 1');
    });

    fireEvent.click(getByLabelText('Mark tests/MP.litmus as forbidden'));

    expect(getByText('ERROR')).toBeTruthy();
    expect(getByText('Completed:').textContent).toBe('Completed: 1/1');
    expect(getByText('Passed:').textContent).toBe('Passed: 0');
    expect(getByText('Failed:').textContent).toBe('Failed: 1');
  });

  it('marks passing and failing results with semantic status classes', async () => {
    const runMultipleCampaigns = vi.fn(
      (_tests: string[], setTestState: (test: string, state: string) => void) => {
        setTestState('tests/MP.litmus', 'PASS');
        setTestState('tests/SB.litmus', 'FAIL');
        return { cancel: vi.fn(), promise: Promise.resolve() };
      },
    );
    const { container, getByRole, getByTestId, getByText } = render(
      <TestsTable
        litmusOptions={['tests/MP.litmus', 'tests/SB.litmus']}
        record="aarch64"
        runMultipleCampaigns={runMultipleCampaigns}
      />,
    );

    fireEvent.click(getByTestId('run-all-run-button'));

    await waitFor(() => {
      expect(getByText('PASS').closest('td')?.classList.contains('run-all__result--pass')).toBe(true);
      expect(getByText('FAIL').closest('td')?.classList.contains('run-all__result--fail')).toBe(true);
    });

    expect(getByRole('progressbar', { name: 'Test run progress: 2 of 2 complete' })).toBeTruthy();
    expect(container.querySelector<HTMLElement>('.run-all__progress-segment--pass')?.style.width).toBe('50%');
    expect(container.querySelector<HTMLElement>('.run-all__progress-segment--fail')?.style.width).toBe('50%');
    expect(getByText('Passed:').classList.contains('run-all__summary-stat--pass')).toBe(true);
    expect(getByText('Failed:').classList.contains('run-all__summary-stat--fail')).toBe(true);
  });
});
