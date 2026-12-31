import { act, fireEvent, render } from '@testing-library/react';
import type { ReactNode } from 'react';
import { beforeEach, expect, it, vi } from 'vitest';
import { RunGraph } from '../runGraph';

type GraphvizProps = { dot: string; options: { engine: string } };
const graphvizMocks = vi.hoisted(() => ({ render: vi.fn<(props: GraphvizProps) => ReactNode>() }));
vi.mock('graphviz-react', () => ({ default: graphvizMocks.render }));

beforeEach(() => {
  vi.stubGlobal('ResizeObserver', class {
    observe = vi.fn();
    disconnect = vi.fn();
  });
  // Graph geometry is exercised with the real renderer in utils/__tests__/graph.spec.ts.
  graphvizMocks.render.mockImplementation(({ dot, options }) => (
    <svg viewBox="0 0 300 200" data-engine={options.engine}>
      <g className="edge">
        <path stroke="#ff0000" />
        <text fontSize="20">{dot.includes('second') ? 'dmb.sy' : 'rf'}</text>
      </g>
    </svg>
  ));
});

it('zooms, expands and filters without repeating Graphviz layout', () => {
  const view = render(<RunGraph dot="digraph G {}" index={0} />);
  const svg = view.getByRole('img', { name: 'Execution graph 1' });
  expect(svg.getAttribute('data-engine')).toBe('neato');
  expect(svg.style.width).toBe('300px');
  const options = graphvizMocks.render.mock.calls.at(-1)![0].options;

  fireEvent.click(view.getByRole('checkbox', { name: 'rf' }));
  expect(svg.querySelector<SVGGElement>('g.edge')?.style.display).toBe('none');
  fireEvent.click(view.getByRole('button', { name: 'Zoom in' }));
  expect(svg.style.width).toBe('375px');
  fireEvent.click(view.getByRole('button', { name: 'Expand' }));
  expect(view.getByRole('region').style.maxHeight).toBe('800px');
  fireEvent.click(view.getByRole('button', { name: 'Fit' }));
  expect(svg.style.width).toBe('300px');
  expect(view.getByRole('img')).toBe(svg);
  expect(graphvizMocks.render.mock.calls.at(-1)![0].options).toBe(options);
});

it('resets zoom and relations for a new graph and infers the engine for older results', () => {
  const view = render(<RunGraph dot="digraph G {}" index={0} />);
  fireEvent.click(view.getByRole('checkbox', { name: 'rf' }));
  fireEvent.click(view.getByRole('button', { name: 'Zoom in' }));

  view.rerender(<RunGraph dot="digraph second { subgraph cluster_proc0 {} }" index={0} />);
  const svg = view.getByRole('img');
  expect(svg.getAttribute('data-engine')).toBe('dot');
  expect(svg.style.width).toBe('300px');
  expect(view.getByRole('checkbox', { name: 'dmb.sy' })).toHaveProperty('checked', true);
  expect(view.queryByRole('checkbox', { name: 'rf' })).toBeNull();
  expect(svg.querySelector<SVGGElement>('g.edge')?.style.display).toBe('');
});

it('defers graphs until they approach the viewport and disconnects on unmount', async () => {
  let notify: IntersectionObserverCallback | undefined;
  const disconnect = vi.fn();
  vi.stubGlobal('IntersectionObserver', class {
    constructor(callback: IntersectionObserverCallback) { notify = callback; }
    observe = vi.fn();
    disconnect = disconnect;
  });
  const view = render(<RunGraph dot="digraph G {}" index={0} engine="circo" />);
  expect(graphvizMocks.render).not.toHaveBeenCalled();
  await act(async () => {
    notify!([{ isIntersecting: true } as IntersectionObserverEntry], {} as IntersectionObserver);
    await Promise.resolve();
  });
  expect(view.getByRole('img').getAttribute('data-engine')).toBe('circo');
  expect(disconnect).toHaveBeenCalled();
  view.unmount();
  expect(disconnect).toHaveBeenCalledTimes(2);
});
