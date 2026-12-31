import { positionGraphLabels } from './graphLayout';

export type GraphEngine = 'dot' | 'neato' | 'circo';

export function getGraphEngine(dot: string, engine?: string): GraphEngine {
  if (engine === 'dot' || engine === 'neato' || engine === 'circo') return engine;
  // Older saved results did not retain DOTCOM. Preserve pinned thread columns.
  if (/\bpos\s*=\s*"[^"]*!"/.test(dot)) return 'neato';
  return /\bsubgraph\s+cluster/.test(dot) ? 'dot' : 'neato';
}

// Keep the familiar relation hues, with enough contrast on the white graph sheet.
const graphColors: Record<string, string> = {
  '#000000': '#243247',
  '#0000ff': '#335acc',
  '#add8e6': '#24728d',
  '#ffa040': '#995000',
  '#ff0000': '#b4232c',
  '#ff00ff': '#8b428b',
  '#00ff00': '#287d3c',
  '#d02090': '#a12872',
  '#4b0082': '#623da4',
  '#d3d3d3': '#626262',
};

type GraphSize = { width: number; height: number; labels: string[] };
const preparedGraphs = new WeakMap<SVGSVGElement, GraphSize>();

export function prepareGraphSvg(svg: SVGSVGElement) {
  const prepared = preparedGraphs.get(svg);
  if (prepared) return prepared;
  positionGraphLabels(svg);
  svg.querySelectorAll('[fill], [stroke]').forEach((element) => {
    for (const attribute of ['fill', 'stroke']) {
      const color = element.getAttribute(attribute)?.toLowerCase();
      if (color && graphColors[color]) element.setAttribute(attribute, graphColors[color]);
    }
  });
  svg.querySelectorAll('g.edge path').forEach((path) => {
    path.setAttribute('stroke-linecap', 'round');
    path.setAttribute('stroke-linejoin', 'round');
  });
  roundGraphGroups(svg);

  const [, , width, height] = (svg.getAttribute('viewBox') ?? '').split(/\s+/).map(Number);
  if (!(width > 0 && height > 0)) return null;

  const fonts = Array.from(svg.querySelectorAll('g.node text, g.edge text'))
    .map((text) => Number(text.getAttribute('font-size')))
    .filter((size) => size > 0);
  // A 6pt MTE label and a 12pt VMSA label should both be readable at 100%.
  const scale = 20 / (fonts.length ? Math.min(...fonts) : 20);
  const labels = [...new Set(Array.from(svg.querySelectorAll('g.edge')).map(getEdgeLabel))]
    .filter(Boolean);
  const graph = { width: width * scale, height: height * scale, labels };
  preparedGraphs.set(svg, graph);
  return graph;
}

function roundGraphGroups(svg: SVGSVGElement) {
  // Style after label placement so the clearance pass keeps the original bounds.
  svg.querySelectorAll('g.cluster > polygon').forEach((polygon) => {
    const points = (polygon.getAttribute('points') ?? '').trim().split(/\s+/).map((point) => point.split(',').map(Number));
    const xs = [...new Set(points.map(([x]) => x))];
    const ys = [...new Set(points.map(([, y]) => y))];
    if (xs.length !== 2 || ys.length !== 2 || ![...xs, ...ys].every(Number.isFinite)) return;
    const rect = svg.ownerDocument.createElementNS('http://www.w3.org/2000/svg', 'rect');
    for (const { name, value } of polygon.attributes) rect.setAttribute(name, value);
    rect.removeAttribute('points');
    const bounds = { x: Math.min(...xs), y: Math.min(...ys), width: Math.abs(xs[1] - xs[0]), height: Math.abs(ys[1] - ys[0]), rx: 5 };
    for (const [name, value] of Object.entries(bounds)) rect.setAttribute(name, String(value));
    const fill = polygon.getAttribute('fill');
    if (!fill || fill === 'none' || fill === 'transparent') {
      const instruction = polygon.parentElement?.querySelector('title')?.textContent?.includes('_poi');
      rect.setAttribute('fill', instruction ? '#ffffff' : '#f7f9fc');
    }
    polygon.replaceWith(rect);
  });
}

function getEdgeLabel(edge: Element) {
  return Array.from(edge.querySelectorAll('text')).map((text) => text.textContent ?? '').join(' ');
}

export function filterGraphSvg(svg: SVGSVGElement, hidden: ReadonlySet<string>) {
  svg.querySelectorAll<SVGGElement>('g.edge').forEach((edge) => {
    edge.style.display = hidden.has(getEdgeLabel(edge)) ? 'none' : '';
  });
}

export function graphSvgForExport(svg: SVGSVGElement, width: number, height: number) {
  const copy = svg.cloneNode(true) as SVGSVGElement;
  copy.removeAttribute('style');
  copy.setAttribute('xmlns', 'http://www.w3.org/2000/svg');
  copy.setAttribute('width', String(Math.ceil(width)));
  copy.setAttribute('height', String(Math.ceil(height)));
  // Keep the complete viewBox and the original fonts, colours and edge visibility.
  return new XMLSerializer().serializeToString(copy);
}
