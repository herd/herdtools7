import { ICampaign, IRun } from '../../views/default/campaign';
import { LocalStorage } from '../../utils/localstorage';

/**
 * Load saved runs from the local storage
 */
export function loadHistory(): ICampaign[] {
  const campaigns = LocalStorage.getItem('campaigns');
  return campaigns ? JSON.parse(campaigns) : [];
}

/**
 * Delete a stored campaign
 * @param {string}  campaign_id   The campaign to delete
 * @returns {void}
 */
export function deleteCampaign(campaign_id: string) {
  const storedCampaigns = LocalStorage.getItem('campaigns');
  if (storedCampaigns !== null) {

    // Remove a specific campaign by its id
    const updatedCampaigns = JSON.parse(storedCampaigns).filter((campaign: ICampaign) => {
      return campaign.id !== campaign_id;
    });

    // Update the local storage
    LocalStorage.setItem('campaigns', JSON.stringify(updatedCampaigns));
  }
}

/**
 * Delete a run from a stored campaign
 * @param {string}  campaign_id   The campaign of which the run is part of
 * @param {number}  run_version   The version to delete
 * @returns {void}
 */
export function deleteRun(campaign_id: string, run_version: number) {
  const storedCampaigns = LocalStorage.getItem('campaigns');
  if (storedCampaigns !== null) {
    const updatedCampaigns: ICampaign[] = JSON.parse(storedCampaigns);

    // Select the campaign of which the version is part of
    const selectedCampaign = updatedCampaigns.find((campaign) => { return campaign.id === campaign_id });
    if (selectedCampaign) {
      Object.assign(selectedCampaign, {
        ...selectedCampaign,

        // Remove a specific run by its version number
        runs: selectedCampaign.runs.filter((run: IRun) => {
          return run.version !== run_version;
        })
      });
    }

    // Update the local storage
    LocalStorage.setItem('campaigns', JSON.stringify(updatedCampaigns));
  }
}

/**
 * Delete the full run history
 * @returns {void}
 */
export function deleteHistory() {
  LocalStorage.setItem('campaigns', JSON.stringify([]));
}

/**
 * Update the run history
 * @returns {void}
 */
export function updateHistory(campaigns: ICampaign[]) {
  LocalStorage.setItem('campaigns', JSON.stringify(campaigns));
}
