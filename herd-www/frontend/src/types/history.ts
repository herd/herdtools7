import { ICampaign } from "../views/default/campaign";

export type HistoryState = ICampaign[];

export enum HISTORY_ACTIONS {
  DELETE_CAMPAIGN = 'DELETE_CAMPAIGN',
  DELETE_HISTORY = 'DELETE_HISTORY',
  DELETE_RUN = 'DELETE_RUN',
  UPDATE_CAMPAIGNS = 'UPDATE_CAMPAIGNS'
}
