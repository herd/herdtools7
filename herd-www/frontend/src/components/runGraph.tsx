import { Button, Checkbox, Dropdown } from '@herd/ui';
import Graphviz from 'graphviz-react';
import { useEffect, useLayoutEffect, useMemo, useRef, useState } from 'react';
import { downloadRaw } from '../utils/files';
import { filterGraphSvg, getGraphEngine, graphSvgForExport, prepareGraphSvg } from '../utils/graph';
import type { DropdownItem } from '../ui/types';
import { useTheme } from '../providers/theme';
import { prepareGraphDot } from '../utils/graphLayout';

interface RunGraphProps {
  index: number;
  dot: string;
  engine?: string;
}

const downloadOptions: DropdownItem[] = [
  { type: 'action', text: 'PNG', value: 'png' },
  { type: 'action', text: 'SVG', value: 'svg' },
];

type GraphSize = NonNullable<ReturnType<typeof prepareGraphSvg>>;

export function RunGraph({ index, dot, engine }: RunGraphProps) {
  const { uiTheme } = useTheme();
  const viewportRef = useRef<HTMLDivElement>(null);
  const svgRef = useRef<SVGSVGElement | null>(null);
  const [graph, setGraph] = useState<GraphSize | null>(null);
  const [viewportWidth, setViewportWidth] = useState(0);
  const [zoom, setZoom] = useState<number | 'fit'>(1);
  const [expanded, setExpanded] = useState(false);
  const [hidden, setHidden] = useState<Set<string>>(new Set());
  const [downloadError, setDownloadError] = useState('');
  const [visible, setVisible] = useState(() => typeof IntersectionObserver === 'undefined');
  const layoutEngine = getGraphEngine(dot, engine);
  const layoutDot = useMemo(() => prepareGraphDot(dot, layoutEngine), [dot, layoutEngine]);
  const options = useMemo(() => ({
    engine: layoutEngine,
    width: null,
    height: null,
    fit: false,
    zoom: false,
    useWorker: false,
    tweenPaths: false,
    tweenShapes: false,
  }), [layoutEngine]);

  // Some tests produce hundreds of executions. Lay out each graph as it nears
  // the viewport, then retain it so scrolling back does not repeat the work.
  useEffect(() => {
    if (visible) return;
    const observer = new IntersectionObserver((entries) => {
      if (entries.some((entry) => entry.isIntersecting)) {
        setVisible(true);
        observer.disconnect();
      }
    }, { rootMargin: '600px' });
    observer.observe(viewportRef.current!);
    return () => observer.disconnect();
  }, [visible]);

  // The existing React wrapper has no render-complete callback. Observe its SVG
  // without tying Graphviz layout to viewport resizing, zoom or filter changes.
  useLayoutEffect(() => {
    const viewport = viewportRef.current!;
    setGraph(null);
    setHidden(new Set());
    setZoom(1);
    setDownloadError('');
    svgRef.current = null;
    const readGraph = () => {
      const svg = viewport.querySelector('svg');
      if (!svg) return;
      svgRef.current = svg;
      setGraph(prepareGraphSvg(svg));
      svg.setAttribute('role', 'img');
      svg.setAttribute('aria-label', `Execution graph ${index + 1}`);
    };
    const observer = new MutationObserver(readGraph);
    observer.observe(viewport, { childList: true, subtree: true, attributes: true, attributeFilter: ['viewBox'] });
    readGraph();
    return () => observer.disconnect();
  }, [dot, layoutEngine, index]);

  useLayoutEffect(() => {
    const viewport = viewportRef.current!;
    const measure = () => setViewportWidth(viewport.clientWidth);
    measure();
    const observer = new ResizeObserver(measure);
    observer.observe(viewport);
    return () => observer.disconnect();
  }, []);

  const maxHeight = expanded ? 800 : 480;
  const fitScale = graph ? Math.min(1, (viewportWidth || graph.width) / graph.width, maxHeight / graph.height) : 1;
  const scale = zoom === 'fit' ? fitScale : zoom;

  useLayoutEffect(() => {
    if (!graph || !svgRef.current) return;
    svgRef.current.style.width = `${graph.width * scale}px`;
    svgRef.current.style.height = `${graph.height * scale}px`;
  }, [graph, scale]);

  useEffect(() => {
    if (svgRef.current) filterGraphSvg(svgRef.current, hidden);
  }, [graph, hidden]);

  function changeZoom(factor: number) {
    setZoom(Math.min(4, Math.max(0.1, scale * factor)));
  }

  async function downloadGraph(filetype: 'png' | 'svg') {
    if (!svgRef.current || !graph) return;
    setDownloadError('');
    const svg = graphSvgForExport(svgRef.current, graph.width, graph.height);
    const blobURL = URL.createObjectURL(new Blob([svg], { type: 'image/svg+xml;charset=utf-8' }));
    try {
      if (filetype === 'svg') {
        downloadRaw(`graph${index + 1}.svg`, blobURL);
        return;
      }
      const img = await new Promise<HTMLImageElement>((resolve, reject) => {
        const image = new Image();
        image.onload = () => resolve(image);
        image.onerror = () => reject(new Error('The graph image could not be created.'));
        image.src = blobURL;
      });
      // Export above screen resolution, bounded for very large execution graphs.
      const resolution = Math.min(2, 8192 / Math.max(graph.width, graph.height));
      const canvas = document.createElement('canvas');
      canvas.width = Math.ceil(graph.width * resolution);
      canvas.height = Math.ceil(graph.height * resolution);
      const context = canvas.getContext('2d');
      if (!context) throw new Error('Image downloads are unavailable in this browser.');
      context.fillStyle = 'white';
      context.fillRect(0, 0, canvas.width, canvas.height);
      context.drawImage(img, 0, 0, canvas.width, canvas.height);
      downloadRaw(`graph${index + 1}.png`, canvas.toDataURL('image/png'));
    } catch (error) {
      setDownloadError(error instanceof Error ? error.message : 'Unable to download the graph.');
    } finally {
      // Let the browser consume an SVG download before releasing its URL.
      setTimeout(() => URL.revokeObjectURL(blobURL), 1000);
    }
  }

  return (
    <li id={`outputImage${index}`} className={`u-list-style-none u-margin-0 output-image${expanded || layoutEngine !== 'neato' || (graph?.width ?? 0) > 640 ? ' output-image--wide' : ''}`}>
      <div className="output-image__toolbar">
        <strong>Graph {index + 1}</strong>
        <div className="output-image__actions">
          <Button theme={uiTheme} size="small" level="tertiary" disabled={!graph || scale <= 0.1} srLabel="Zoom out" onClick={() => changeZoom(1 / 1.25)}>−</Button>
          <span className="output-image__zoom">{Math.round(scale * 100)}%</span>
          <Button theme={uiTheme} size="small" level="tertiary" disabled={!graph || scale >= 4} srLabel="Zoom in" onClick={() => changeZoom(1.25)}>+</Button>
          <Button theme={uiTheme} size="small" level="tertiary" disabled={!graph} onClick={() => setZoom('fit')}>Fit</Button>
          <Button theme={uiTheme} size="small" level="tertiary" disabled={!graph} onClick={() => setZoom(1)}>100%</Button>
          <Button theme={uiTheme} size="small" level="tertiary" aria-expanded={expanded} aria-controls={`graph-viewport-${index}`} onClick={() => setExpanded((current) => !current)}>{expanded ? 'Collapse' : 'Expand'}</Button>
          <Dropdown theme={uiTheme} data={downloadOptions} srLabel="Download graph"
            dropdownChangeHandler={(event) => { void downloadGraph(event.value as 'png' | 'svg'); }}
            trigger={<Button theme={uiTheme} level="secondary" size="small" disabled={!graph}>Download</Button>}
          />
        </div>
      </div>
      <div id={`graph-viewport-${index}`} ref={viewportRef} className="output-image__viewport" style={{ maxHeight }} tabIndex={0} role="region" aria-label={`Graph ${index + 1}, scroll to explore`}>
        {visible && <Graphviz key={`${layoutEngine}:${dot}`} className="output-diagram" dot={layoutDot} options={options} />}
      </div>
      {!graph && <p className="output-image__message" role="status">Rendering graph…</p>}
      {downloadError && <p className="output-image__message" role="alert">{downloadError}</p>}
      {graph && graph.labels.length > 0 && (
        <div className="output-image__filters" role="group" aria-label={`Relationships in graph ${index + 1}`}>
          <span>Show relations</span>
          {graph.labels.map((label) => (
            <Checkbox theme={uiTheme} key={label} label={label} checked={!hidden.has(label)}
              checkToggleHandler={({ checked }) => setHidden((previous) => {
                const next = new Set(previous);
                if (checked) next.delete(label); else next.add(label);
                return next;
              })}
            />
          ))}
        </div>
      )}
    </li>
  );
}
