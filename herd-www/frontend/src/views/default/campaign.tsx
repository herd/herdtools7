import { jerdAsPromise } from "../../services/herd";
import { getCatIncludeBase } from "../../utils/catIncludes";

/**
 * Interface describing a campaign, which has the following properties:
 * @param id - the unique user id, generated once for every new campaign
 * @param record - the name of the selected record (a different one will result in a different campaign)
 * @param cat - the name of the selected cat file (a different one will result in a different campaign)
 * @param litmus - the name of the selected litmus file (a different one will result in a different campaign)
 * @param runs - the associated list of runs, which describes the differences between the differences of each campaign
 */
export interface ICampaign {
  id: string;
  title: string;
  record: string;
  cat: string | undefined;
  litmus: string | undefined;
  runs: IRun[];
  lastVersion: number;
}

export class Campaign implements ICampaign {
  id: string;
  title: string;
  record: string;
  cat: string | undefined;
  litmus: string | undefined;
  runs: IRun[];
  lastVersion: number;

  constructor(
    id: string,
    title: string,
    record: string,
    cat: string | undefined,
    litmus: string | undefined,
    run: IRun,
    lastVersion = 1,
  ) {
    this.id = id;
    this.title = title;
    this.record = record;
    this.cat = cat;
    this.litmus = litmus;

    this.runs = [savedRun(run)];
    this.lastVersion = lastVersion;
  }
}

/**
 * function that adds a new run to an already existing campaign
 * @param campaign - the campaign to update
 * @param run - the run to be added
 */
export function addRun(campaign: ICampaign, run: IRun) {
  campaign.runs.push(savedRun(run));
  campaign.lastVersion = campaign.lastVersion + 1;
}

// History stores the inputs needed for replay, leaving displayed results intact.
function savedRun({ version, date, input }: IRun): IRun {
  return { version, date, input };
}

/**
 * function that compares the current selected record, cat and litmus with a
 * given campaign in order to check whether a new campaign should be created
 * @param campaign - the campaign whose parameters will be used in the comparison
 * @param record - the currrent record
 * @param cat - the current selected cat file
 * @param litmus - the current selected litmus file
 * @returns true if any of these parameters are different (so a new campaign needs to be created),
 * false otherwise
 */
export function returnNewCampaign(
  campaign: ICampaign,
  record: string,
  cat: string | undefined,
  litmus: string | undefined
): boolean {
  return (
    campaign.record !== record ||
    campaign.cat !== cat ||
    campaign.litmus !== litmus
  );
}

export interface IRun {
  version: number;
  date: Date;
  input : {
    litmusTxt: string;
    catTxt: string;
    cfgTxt: string;
  }
}

export interface IRunWithResult extends IRun {
  output: {
    eventStructures: string[];
    herd: string;
    dotcom?: string;
  }
  inputNames?: {
    litmusFileName: string;
    catFileName: string;
    record: string;
  }
}

export async function getRunResult(run: IRun, campaign: ICampaign): Promise<IRunWithResult> {
  const jerdResult = await jerdAsPromise('', run.input.catTxt, run.input.litmusTxt, run.input.cfgTxt, getCatIncludeBase(campaign.cat ?? ''));

  let inputNames = undefined;

  if (campaign.litmus && campaign.cat) {
    inputNames = {
      catFileName: campaign.cat,
      litmusFileName: campaign.litmus,
      record: campaign.record
    };
  }

  return {
    ...run,
    output: {
      eventStructures: jerdResult.dotOutputs,
      herd: jerdResult.output,
      dotcom: jerdResult.dotcom,
    },
    inputNames
  }
}
