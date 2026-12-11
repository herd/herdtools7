import { useState, type ReactElement, SetStateAction, useEffect } from 'react';

import { HISTORY_ACTIONS, HistoryState } from '../../types/history';
import { INTERFACE_ACTIONS, InterfaceState } from '../../types/interface';

import { ICampaign, IRun, IRunWithResult, getRunResult } from '../../views/default/campaign';

import { openFiles } from '../../views/default/types';
import { LocalStorage } from '../../utils/localstorage';

import './styles.scss';

type HistoryComponent = {
  history: HistoryState,
  historyDispatch: any,
  interfaceDispatch: any,
  interfaceState: InterfaceState,
  setDisplayedRun: React.Dispatch<SetStateAction<IRunWithResult|undefined>>,
  changeRecord: (record: string) => Promise<void>,
  setOpenCats: React.Dispatch<SetStateAction<openFiles>>,
  setOpenLitmuses: React.Dispatch<SetStateAction<openFiles>>,
  setSelectedCat: React.Dispatch<SetStateAction<string>>,
  setSelectedLitmus: React.Dispatch<SetStateAction<string>>,
  isFileModifiedFromOriginal: (fileName: string, fileContents: string) => Promise<boolean>
}

type CampaignComponent = {
  campaign: ICampaign
}

function History({ history, historyDispatch, interfaceDispatch, interfaceState, setDisplayedRun, setOpenCats, setOpenLitmuses, setSelectedCat, setSelectedLitmus, isFileModifiedFromOriginal, changeRecord}: HistoryComponent): ReactElement {

  const tabIndex = interfaceState.isHistoryVisible ? 0 : -1;

  useEffect(() => {
    if (tabIndex === 0) {
      document.getElementById('btnCloseHistory')?.focus();
    }
  });

  function deleteCampaign(campaign_id: string) {
    historyDispatch({ type: HISTORY_ACTIONS.DELETE_CAMPAIGN, campaign_id });
  }

  function deleteRun(campaign_id: string, run_version: number) {
    historyDispatch({ type: HISTORY_ACTIONS.DELETE_RUN, campaign_id, run_version });
  }

  function deleteHistory() {
    historyDispatch({ type: HISTORY_ACTIONS.DELETE_HISTORY });
  }

  async function loadHistoricRun(campaign_id: string, run_version: number) {
    // Hide current run to show that it's loading the new run
    setDisplayedRun(undefined);

    // timeout to let state update
    await new Promise((resolve) => setTimeout(resolve, 100));

    const campaign = history.find((campaign) => campaign.id === campaign_id)!;
    const run = campaign.runs.find((run: IRun) => run.version === run_version)!;

    await changeRecord(campaign.record);

    // update the run
    setDisplayedRun(await getRunResult(run, campaign));

    // update the editors
    const selectedCat = campaign.cat!;
    const selectedLitmus = campaign.litmus!;

    setOpenCats((cats) => {
      const newCats: openFiles = {
        [selectedCat]: {
          content: run.input.catTxt,
          loading: false,
          modified: false,
          modifiedFromOriginal: false,
          readOnly: false
        }
      }

      const newFiles = {
        ...cats,
        ...newCats
      };
      LocalStorage.setItem("openCats", JSON.stringify(newFiles));
      return newFiles;
    });

    setSelectedCat(selectedCat);

    setOpenLitmuses((litmuses) => {
      const newLitmuses: openFiles = {
        [selectedLitmus]: {
          content: run.input.litmusTxt,
          loading: false,
          modified: false,
          modifiedFromOriginal: false,
          readOnly: false
        }
      }
      const newFiles = {
        ...litmuses,
        ...newLitmuses
      };
      LocalStorage.setItem("openLitmuses", JSON.stringify(newFiles));
      return newFiles;
    });

    setSelectedLitmus(selectedLitmus);

    if ((await isFileModifiedFromOriginal(selectedLitmus, run.input.litmusTxt)) === true) {
      setOpenLitmuses((litmuses) => {
        const newLitmus: openFiles = {
          [selectedLitmus]: {
            ...litmuses[selectedLitmus],
            modifiedFromOriginal: true
          }
        };
        const newFiles = {
          ...litmuses,
          ...newLitmus
        }
        LocalStorage.setItem("openLitmuses", JSON.stringify(newFiles));
        return newFiles;
      });
    }

    if ((await isFileModifiedFromOriginal(selectedCat, run.input.catTxt)) === true) {
      setOpenCats((cats) => {
        const newCat: openFiles = {
          [selectedCat]: {
            ...cats[selectedCat],
            modifiedFromOriginal: true
          }
        };
        const newFiles = {
          ...cats,
          ...newCat
        }
        LocalStorage.setItem("openLitmuses", JSON.stringify(newFiles));
        return newFiles;
      });
    }
  }

  function closeHistoryPanel() {
    interfaceDispatch({ type: INTERFACE_ACTIONS.UPDATE_HISTORY_VISIBILITY, value: false });
  }

  function CampaignEl({ campaign }: CampaignComponent): ReactElement {
    const [infoToggled, setInfoToggled] = useState<boolean>(false);

    function toggleCampaignInfo() {
      setInfoToggled(!infoToggled);
    }

    return (
      <li className="u-flex u-flex-column u-gap-1/2">
        <span className="history__list-record u-flex u-flex-column u-bg-color-surface-soft dark:u-bg-color-overlay-dark u-gap-1/2">
          <span className="u-flex u-gap-1/2 u-justify-content-between u-align-items-center u-margin-bottom-1/2 u-padding-right-1">
            <span className="record__title">{campaign.title}</span>
            <span className="u-flex u-gap-1/2">
              <button className={`c-button is-small ${!infoToggled ? 'is-tertiary' : 'is-primary'} u-flex-shrink-0`} onClick={toggleCampaignInfo} aria-label={`Show additional info for ${campaign.title} campaign`} aria-expanded={infoToggled} aria-controls={`history_info_${campaign.id}`} tabIndex={tabIndex}>
                <span className="fa-solid fa-info"></span>
              </button>
              <button className="c-button is-small is-tertiary u-flex-shrink-0" onClick={() => { deleteCampaign(campaign.id) }} aria-label={`Delete ${campaign.title} record`} tabIndex={tabIndex}>
                <span className="fa-solid fa-trash"></span>
              </button>
            </span>
          </span>
          <ul id={`history_info_${campaign.id}`} className="u-flex-column u-gap-1/2 u-margin-0 u-padding-0 u-padding-left-1 u-font-size-90%" style={{ display: infoToggled ? 'flex' : 'none' }}>
            <li className="u-flex u-flex-row u-align-items-center u-gap-3/4 u-margin-0"><span className="fa-solid fa-calendar"/> {campaign.runs?.[0]?.date ? new Date(campaign.runs?.[0].date).toLocaleDateString() : 'N/A'}</li>
            <li className="u-flex u-flex-row u-align-items-center u-gap-3/4 u-margin-0"><span className="fa-solid fa-cat"/> {campaign.cat}</li>
            <li className="u-flex u-flex-row u-align-items-center u-gap-3/4 u-margin-0"><span className="fa-solid fa-flask"/> {campaign.litmus}</li>
          </ul>
        </span>
        <ul className="u-flex u-flex-column u-gap-1 u-padding-0">{campaign.runs?.slice(0)?.reverse().map((run: IRun) => {
          return <li key={run.version} className="u-margin-0">
            <span className="u-flex u-gap-1/2 u-justify-content-between u-align-items-center u-padding-right-1">
              <button className="history__run c-anchor u-padding-0" onClick={(evt) => { evt.preventDefault(); loadHistoricRun(campaign.id, run.version) }} aria-label={`Load run ${run.version + 1} for record ${campaign.title}`} tabIndex={tabIndex}>
                <span className="u-flex u-gap-3/4">
                  <span>[{run.version + 1}]</span>
                  <span><time>{new Date(run.date).toLocaleTimeString()}</time> on <time>{new Date(run.date).toLocaleDateString()}</time></span>
                </span>
              </button>
              <button className="c-button is-small is-tertiary u-flex-shrink-0" onClick={() => { deleteRun(campaign.id, run.version) }} aria-label={`Delete run ${run.version} for record ${campaign.title}`} tabIndex={tabIndex}>
                <span className="fa-solid fa-trash"></span>
              </button>
            </span>
          </li>})}
        </ul>
      </li>
    );
  }

  return (
    <div className="history u-gap-2">
      <div className="u-flex u-justify-space-between u-padding-left-1/2 u-padding-right-1">
        <span className="u-flex-1">History</span>
        <button id="btnCloseHistory" className="c-button is-small is-primary" onClick={closeHistoryPanel} aria-label="Close history panel" tabIndex={tabIndex}>
          <span className="fa-solid fa-times"></span>
        </button>
      </div>
      <div className="history__list">
        <ul className="history__list-items u-flex u-flex-column u-gap-2">
          {history?.slice(0)?.reverse().map((campaign: ICampaign) => {
            return <CampaignEl key={campaign.id} campaign={campaign} />;
          })}
        </ul>
      </div>
      <div className="history__actions u-padding-right-1">
        <button className="c-button is-small is-tertiary" onClick={deleteHistory} disabled={history?.length == 0} tabIndex={tabIndex}>
          <span className="u-display-grid u-grid-auto-flow-column u-align-items-center u-gap-1/2">
            <span className="fa-solid fa-trash"></span> Delete History
          </span>
        </button>
      </div>
    </div>
  )
}

export default History
