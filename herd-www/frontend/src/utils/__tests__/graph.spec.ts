import { createRequire } from 'node:module';
import { describe, expect, it } from 'vitest';
import { filterGraphSvg, getGraphEngine, graphSvgForExport, prepareGraphSvg } from '../graph';
import { placeGraphLabel, prepareGraphDot } from '../graphLayout';
import mixed from './fixtures/mixed.dot?raw';
import vmsa from './fixtures/vmsa.dot?raw';

// Exercise the same Graphviz build used by the browser.
const viz = createRequire(import.meta.url)('viz.js') as (dot: string, options: { engine: string; format: string }) => string;
type Layout = {
  objects: { name: string; pos?: string; width: string; height: string }[];
  edges: { label: string; pos: string }[];
};

describe('execution graphs', () => {
  it.each([['mixed-size', mixed, 'neato'], ['nested VMSA', vmsa, 'dot']] as const)(
    'preserves %s events and relations while separating nodes and parallel arrows', (_name, dot, engine) => {
      expect(getGraphEngine(dot)).toBe(engine);
      const prepared = prepareGraphDot(dot, engine);
      const before = JSON.parse(viz(dot, { engine, format: 'json' })) as Layout;
      const after = JSON.parse(viz(prepared, { engine, format: 'json' })) as Layout;
      expect(after.objects.map((node) => node.name)).toEqual(before.objects.map((node) => node.name));
      expect(after.edges.map((edge) => edge.label)).toEqual(before.edges.map((edge) => edge.label));
      expect(new Set(after.edges.map((edge) => edge.pos)).size).toBe(after.edges.length);
      const nodes = after.objects.filter((node) => node.pos).map((node) => ({
        x: Number(node.pos!.split(',')[0]), y: Number(node.pos!.split(',')[1]),
        width: Number(node.width) * 72, height: Number(node.height) * 72,
      }));
      nodes.forEach((a, i) => nodes.slice(i + 1).forEach((b) => {
        expect(Math.abs(a.x - b.x) >= (a.width + b.width) / 2 || Math.abs(a.y - b.y) >= (a.height + b.height) / 2).toBe(true);
      }));
      expect([...prepared.matchAll(/\bpos="([^"]+)"/g)].map((match) => match[1]))
        .toEqual([...dot.matchAll(/\bpos="([^"]+)"/g)].map((match) => match[1]));
    },
  );

  it('honours explicit engines, fonts and ports', () => {
    expect(getGraphEngine(mixed, 'circo')).toBe('circo');
    const custom = mixed.replace('label="ca"', 'label="ca", tailport=n, headport=s, fontname="Courier"');
    const prepared = prepareGraphDot(custom, 'neato');
    expect(prepared).toContain('tailport=n, headport=s, fontname="Courier", color="blue"');
    expect(viz(prepared, { engine: 'neato', format: 'svg' })).toContain('font-family="Courier,monospace"');
  });

  it('moves a label clear of crossing lines and nearby text', () => {
    const placed = placeGraphLabel({ x: 0, y: 0, width: 20, height: 10 },
      [{ x: 10, y: 50 }, { x: 10, y: -20 }, { x: 10, y: 12 }, { x: 10, y: 25 }],
      [{ x: 0, y: -30, width: 20, height: 20 }], [[{ x: -100, y: 5 }, { x: 100, y: 5 }]], 3);
    expect(placed).toEqual({ x: 0, y: 20, width: 20, height: 10 });
  });

  it('exports the complete styled graph and punctuation-bearing filters independently of zoom', () => {
    const svg = new DOMParser().parseFromString(viz(prepareGraphDot(vmsa, 'dot'), { engine: 'dot', format: 'svg' }), 'image/svg+xml').documentElement as unknown as SVGSVGElement;
    svg.querySelector('g.edge text')!.textContent = 'dmb.sy';
    const graph = prepareGraphSvg(svg)!;
    const viewBox = svg.getAttribute('viewBox');
    filterGraphSvg(svg, new Set(['dmb.sy']));
    svg.style.width = '30px';
    const copy = new DOMParser().parseFromString(graphSvgForExport(svg, graph.width, graph.height), 'image/svg+xml').documentElement;
    expect(copy.getAttribute('width')).toBe(String(Math.ceil(graph.width)));
    expect(copy.getAttribute('height')).toBe(String(Math.ceil(graph.height)));
    expect(copy.getAttribute('viewBox')).toBe(viewBox);
    expect(copy.hasAttribute('style')).toBe(false);
    expect(copy.querySelector('g.edge')?.getAttribute('style')).toContain('display: none');
    expect(copy.querySelector('g.cluster rect')?.getAttribute('rx')).toBe('5');
    expect(copy.querySelector('g.cluster polygon')).toBeNull();
    expect(copy.querySelector('text')?.getAttribute('font-family')).toContain('Helvetica');
    expect(svg.style.width).toBe('30px');
    filterGraphSvg(svg, new Set());
    expect(svg.querySelector<SVGGElement>('g.edge')?.style.display).toBe('');
  });
});
