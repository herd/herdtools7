import type { GraphEngine } from './graph';

interface GraphRect { x: number; y: number; width: number; height: number }
interface GraphPoint { x: number; y: number }
type Segment = readonly [GraphPoint, GraphPoint];

export function prepareGraphDot(dot: string, engine: GraphEngine) {
  // Set fonts before layout; a later CSS override invalidates text geometry.
  const styled = dot.replace(/^(\s*digraph\s+\w+\s*\{)/, '$1\ngraph [fontname="Helvetica"];\nnode [fontname="Helvetica"];\nedge [fontname="Helvetica"];');
  // Herd's estimated minimum widths can be much wider than the rendered text.
  // Size unboxed events from their font metrics so arrows meet the event label.
  const sized = styled.replace(/^(\s*\w+\s*\[((?:[^"\]\n]|"(?:\\.|[^"\\])*")*))\]/gm, (statement: string, start: string, attributes: string) => {
    const values = new Map(Array.from(attributes.matchAll(/(\w+)\s*=\s*("(?:\\.|[^"\\])*"|[^,\s]+)/g), (match) => [match[1], match[2].replace(/^"|"$/g, '')]));
    return engine === 'neato' && values.get('shape') === 'none' && values.get('fixedsize') !== 'true'
      ? `${start}, width=0, height=0, margin="0.06,0.04"]`
      : statement;
  });
  // Uniform expansion preserves pinned columns, row ordering and mixed-event
  // offsets. It also gives neato room to draw edges between invisible node boxes.
  const spacing = engine === 'neato' ? 'overlap=scale, sep="+8", ' : '';
  const routed = engine === 'neato' ? separateParallelEdges(sized) : sized;
  return routed.replace(/}\s*$/, `graph [${spacing}pad="0.25"];\n}`);
}

function separateParallelEdges(dot: string) {
  // The bundled neato can draw parallel splines on exactly the same path.
  // Give them distinct attachment points while retaining obstacle-aware routing.
  const positions = new Map<string, GraphPoint>();
  for (const match of dot.matchAll(/^\s*(\w+)\s*\[.*?\bpos="([\d.+-]+),([\d.+-]+)!"/gm)) {
    positions.set(match[1], { x: Number(match[2]), y: Number(match[3]) });
  }
  const edges = /^([ \t]*)(\w+)\s*->\s*(\w+)\s*\[((?:[^"\]\n]|"(?:\\.|[^"\\])*")*)\]/gm;
  const groups = new Map<string, RegExpMatchArray[]>();
  for (const match of dot.matchAll(edges)) {
    const key = [match[2], match[3]].sort().join(':');
    const group = groups.get(key) ?? [];
    group.push(match);
    groups.set(key, group);
  }
  const ports = new Map<number, string>();
  for (const group of groups.values()) {
    if (group.length < 2) continue;
    const from = positions.get(group[0][2]);
    const to = positions.get(group[0][3]);
    if (!from || !to || (from.x === to.x && from.y === to.y)) continue;
    const vertical = Math.abs(from.y - to.y) > Math.abs(from.x - to.x);
    const choices = vertical ? ['e', 'w', 'ne', 'nw', 'se', 'sw', 'n', 's'] : ['n', 's', 'ne', 'se', 'nw', 'sw', 'e', 'w'];
    group.forEach((match, i) => {
      if (i < choices.length && !/\b(?:headport|tailport)\s*=/.test(match[4])) ports.set(match.index!, choices[i]);
    });
  }
  return dot.replace(edges, (statement: string, _space: string, _from: string, _to: string, _attrs: string, offset: number) => {
    const port = ports.get(offset);
    return port ? `${statement.slice(0, -1)}, tailport=${port}, headport=${port}]` : statement;
  });
}

function intersects(a: GraphRect, b: GraphRect) {
  return a.x < b.x + b.width && b.x < a.x + a.width && a.y < b.y + b.height && b.y < a.y + a.height;
}

function padded(rect: GraphRect, gap: number): GraphRect {
  return { x: rect.x - gap, y: rect.y - gap, width: rect.width + 2 * gap, height: rect.height + 2 * gap };
}

function segmentHitsRect([a, b]: Segment, rect: GraphRect) {
  let low = 0;
  let high = 1;
  for (const [start, delta, min, max] of [
    [a.x, b.x - a.x, rect.x, rect.x + rect.width],
    [a.y, b.y - a.y, rect.y, rect.y + rect.height],
  ]) {
    if (Math.abs(delta) < 1e-9) {
      if (start < min || start > max) return false;
    } else {
      const t1 = (min - start) / delta;
      const t2 = (max - start) / delta;
      low = Math.max(low, Math.min(t1, t2));
      high = Math.min(high, Math.max(t1, t2));
      if (low > high) return false;
    }
  }
  return true;
}

/** Find a label position clear of nodes, previously placed labels and lines. */
export function placeGraphLabel(
  original: GraphRect,
  candidates: GraphPoint[],
  occupied: GraphRect[],
  segments: Segment[],
  gap: number,
): GraphRect {
  const choices = [original, ...candidates.map((center) => ({
    x: center.x - original.width / 2,
    y: center.y - original.height / 2,
    width: original.width,
    height: original.height,
  }))];
  // Prefer the nearest clear position to keep labels associated with their edge.
  choices.sort((a, b) => Math.hypot(a.x - original.x, a.y - original.y) - Math.hypot(b.x - original.x, b.y - original.y));
  return choices.find((rect) => {
    const clearance = padded(rect, gap);
    return !occupied.some((obstacle) => intersects(clearance, obstacle)) &&
      !segments.some((segment) => segmentHitsRect(segment, clearance));
  }) ?? original;
}

function pathSegments(path: SVGPathElement): Segment[] {
  const length = path.getTotalLength();
  const count = Math.max(1, Math.ceil(length / 4));
  const segments: Segment[] = [];
  let previous = path.getPointAtLength(0);
  for (let i = 1; i <= count; i++) {
    const point = path.getPointAtLength(length * i / count);
    segments.push([previous, point]);
    previous = point;
  }
  return segments;
}

function moveText(text: SVGTextElement, dx: number, dy: number) {
  text.setAttribute('x', String(Number(text.getAttribute('x')) + dx));
  text.setAttribute('y', String(Number(text.getAttribute('y')) + dy));
}

/** Graphviz's bundled font metrics differ from browser glyph metrics. Use the
 * actual SVG text bounds for the final label placement, before computing its size.
 */
export function positionGraphLabels(svg: SVGSVGElement) {
  if (typeof svg.getBBox !== 'function') return;
  const occupied: GraphRect[] = Array.from(svg.querySelectorAll<SVGGraphicsElement>('g.node, g.graph > text'))
    .map((element) => element.getBBox());
  const paths = Array.from(svg.querySelectorAll<SVGPathElement>('g.edge path'));
  const segments = paths.flatMap(pathSegments);
  // Cluster boundaries should not run through a relation label either.
  svg.querySelectorAll<SVGPolygonElement>('g.cluster polygon, g.edge polygon').forEach((polygon) => {
    const points = Array.from(polygon.points);
    points.forEach((point, i) => segments.push([point, points[(i + 1) % points.length]]));
  });
  // Keep cluster headings on their own title row, but slide them away from
  // arrows that enter/leave the cluster through that row.
  const headings = Array.from(svg.querySelectorAll<SVGTextElement>('g.cluster > text'));
  const headingBounds: GraphRect[] = headings.map((text) => text.getBBox());
  headings.forEach((text, i) => {
    const original = headingBounds[i];
    const cluster = text.parentElement?.querySelector('polygon')?.getBBox();
    if (!cluster) return;
    const gap = Math.max(1, original.height / 5);
    const candidates: GraphPoint[] = [];
    for (let x = cluster.x + gap + original.width / 2; x < cluster.x + cluster.width - gap - original.width / 2; x += gap) {
      candidates.push({ x, y: original.y + original.height / 2 });
    }
    const obstacles = [...occupied, ...headingBounds.filter((_, j) => j !== i)];
    let placed = placeGraphLabel(original, candidates, obstacles, segments, gap);
    if (placed === original) {
      const oppositeY = original.y < cluster.y + cluster.height / 2
        ? cluster.y + cluster.height - gap * 2 - original.height / 2
        : cluster.y + gap * 2 + original.height / 2;
      placed = placeGraphLabel(original, candidates.map(({ x }) => ({ x, y: oppositeY })), obstacles, segments, gap);
    }
    moveText(text, placed.x - original.x, placed.y - original.y);
    headingBounds[i] = placed;
  });
  occupied.push(...headingBounds);
  const labels = Array.from(svg.querySelectorAll<SVGGElement>('g.edge')).flatMap((edge) => {
    const texts = Array.from(edge.querySelectorAll('text'));
    if (!texts.length) return [];
    const boxes = texts.map((text) => text.getBBox());
    const x = Math.min(...boxes.map((box) => box.x));
    const y = Math.min(...boxes.map((box) => box.y));
    const bounds = { x, y, width: Math.max(...boxes.map((box) => box.x + box.width)) - x, height: Math.max(...boxes.map((box) => box.y + box.height)) - y };
    return [{ texts, bounds, path: edge.querySelector('path') }];
  }).sort((a, b) => b.bounds.width - a.bounds.width);
  for (const { texts, bounds: original, path } of labels) {
    if (!path || !original.width) continue;
    const gap = Math.max(1, original.height / 5);
    const length = path.getTotalLength();
    const candidates: GraphPoint[] = [];
    for (const fraction of [0.5, 0.35, 0.65, 0.2, 0.8, 0.1, 0.9]) {
      const point = path.getPointAtLength(length * fraction);
      const before = path.getPointAtLength(Math.max(0, length * fraction - 1));
      const after = path.getPointAtLength(Math.min(length, length * fraction + 1));
      const magnitude = Math.hypot(after.x - before.x, after.y - before.y) || 1;
      const nx = -(after.y - before.y) / magnitude;
      const ny = (after.x - before.x) / magnitude;
      const distance = Math.abs(nx) * original.width / 2 + Math.abs(ny) * original.height / 2 + gap * 2;
      for (const multiplier of [1, -1, 1.5, -1.5, 2, -2, 3, -3]) {
        candidates.push({ x: point.x + nx * distance * multiplier, y: point.y + ny * distance * multiplier });
      }
    }
    const placed = placeGraphLabel(original, candidates, occupied, segments, gap);
    texts.forEach((text) => moveText(text, placed.x - original.x, placed.y - original.y));
    occupied.push(placed);
  }

  // Include moved labels, arrowheads and all original content in the SVG bounds.
  const bounds = svg.getBBox();
  const padding = 8;
  svg.setAttribute('viewBox', `${bounds.x - padding} ${bounds.y - padding} ${bounds.width + padding * 2} ${bounds.height + padding * 2}`);
}
