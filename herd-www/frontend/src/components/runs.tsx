import { IRunWithResult } from "../views/default/campaign";
import { RunGraph } from "./runGraph";

import './runs.scss';

interface RunsProps {
  displayedRun: IRunWithResult | undefined;
}

function renderDisplayedRun(displayedRun: IRunWithResult) {
  const hasOutput = displayedRun.output.herd.trim().length > 0 || displayedRun.output.eventStructures.length > 0;

  return (
    <div className="run-output">
      <div className="run-output__summary">
        <div className="run-output__status-card">
          <span className={`run-output__status-icon fa-solid ${hasOutput ? 'fa-check' : 'fa-spinner'}`} aria-hidden="true"></span>
          <div>
            <span className="run-output__label">Status</span>
            <strong>{hasOutput ? 'Run complete' : 'Preparing output'}</strong>
          </div>
        </div>
        <dl className="run-output__metadata">
          <div>
            <dt>Architecture</dt>
            <dd>{displayedRun.inputNames?.record ?? 'Custom'}</dd>
          </div>
          <div>
            <dt>Litmus test</dt>
            <dd>{displayedRun.inputNames?.litmusFileName ?? 'Custom input'}</dd>
          </div>
          <div>
            <dt>Memory model</dt>
            <dd>{displayedRun.inputNames?.catFileName ?? 'Custom input'}</dd>
          </div>
          <div>
            <dt>Run at</dt>
            <dd><time>{new Date(displayedRun.date).toLocaleTimeString()}</time></dd>
          </div>
        </dl>
      </div>

      <div className="run-output__text-panel">
        <div className="run-output__panel-heading">
          <div>
            <span className="run-output__label">Herd output</span>
            <h3>Text result</h3>
          </div>
          <span className="run-output__format">Plain text</span>
        </div>
        <pre
          id="herdOutput"
          className="output_text"
        >
          {displayedRun.output.herd || 'The simulator is preparing the result…'}
        </pre>
      </div>

      {displayedRun.output.eventStructures.length > 0 ? (
        <div className="output-diagrams">
          <div className="run-output__panel-heading">
            <div>
              <span className="run-output__label">Visual output</span>
              <h3>Architecturally allowed executions</h3>
            </div>
            <span className="run-output__format">{displayedRun.output.eventStructures.length} generated</span>
          </div>
          <ol id="outputImagesList" className="u-display-grid u-grid-columns-1 lg:u-grid-columns-2 u-gap-1 u-margin-0">
            {displayedRun.output.eventStructures.map((dot, i) => (
              <RunGraph key={i} dot={dot} index={i} engine={displayedRun.output.dotcom} />
            ))}
          </ol>
        </div>
      ) : null}
    </div>
  )
}

export function Runs({ displayedRun }: RunsProps) {
  return (
    <div className="runs-layout">
      <div className="runs-layout__content">
        {displayedRun ? (
          renderDisplayedRun(displayedRun)
        ) : null}
      </div>
    </div>

  )
}
