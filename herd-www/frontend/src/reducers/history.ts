import { HISTORY_ACTIONS, HistoryState } from '../types/history';

import { deleteCampaign, deleteHistory, deleteRun, loadHistory, updateHistory } from '../services/history';

/**
 * Update the history state
 */
export function historyReducer(state: HistoryState, action: any) {
  switch(action.type) {

  case HISTORY_ACTIONS.DELETE_RUN:
    deleteRun(action.campaign_id, action.run_version);
    return loadHistory();

  case HISTORY_ACTIONS.DELETE_CAMPAIGN:
    deleteCampaign(action.campaign_id);
    return loadHistory();

  case HISTORY_ACTIONS.DELETE_HISTORY:
    deleteHistory()
    return loadHistory();

  case HISTORY_ACTIONS.UPDATE_CAMPAIGNS:
    updateHistory(action.campaigns);
    return loadHistory();

  default:
    return state;
  }
}
