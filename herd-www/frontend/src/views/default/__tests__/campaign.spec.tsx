import {
  addRun,
  Campaign,
  getRunResult,
  ICampaign,
  IRun,
  IRunWithResult,
  returnNewCampaign,
} from "../campaign";

import { expect, it, vi } from "vitest";

const herdMocks = vi.hoisted(() => ({
  jerdAsPromise: vi.fn()
}));

vi.mock("../../../services/herd", () => herdMocks);

const r1: IRun = {
  date: new Date(),
  input: {
    catTxt: "test-cat-txt",
    litmusTxt: "test-litmus-txt",
    cfgTxt: "test-cfg"
  },
  version: 1
};

const r2: IRun = {
  date: new Date(),
  input: {
    catTxt: "test-cat-txt",
    litmusTxt: "test-litmus-txt",
    cfgTxt: "test-cfg"
  },
  version: 2
};
const c1: ICampaign = new Campaign(
  "test-id",
  "test-title",
  "test-record",
  "test-cat",
  "test-litmus",
  r1
);

it("run is added", async () => {
  addRun(c1, r2);
  expect(c1.runs).toHaveLength(2);
});

it("saves only run inputs without removing the displayed result", () => {
  const displayed: IRunWithResult = Object.freeze({
    ...r1,
    output: { herd: "Ok\n", eventStructures: ["digraph G {}"] },
    inputNames: { record: "x86", catFileName: "sc.cat", litmusFileName: "MP.litmus" },
  });
  const campaign = new Campaign("id", "title", "x86", "sc.cat", "MP.litmus", displayed);
  addRun(campaign, displayed);

  expect(campaign.runs).toEqual([r1, r1]);
  expect(campaign.lastVersion).toBe(2);
  expect(campaign.runs[0]).not.toBe(displayed);
  expect(campaign.runs[1]).not.toBe(displayed);
  expect(displayed.output.herd).toBe("Ok\n");
  expect(displayed.inputNames?.litmusFileName).toBe("MP.litmus");
});

it("it is correctly determined whether to generate a new campaign or not", async () => {
  expect(
    returnNewCampaign(c1, "another-test-record", "test-cat", "test-litmus")
  ).toBe(true);
  expect(
    returnNewCampaign(c1, "test-record", "another-test-cat", "test-litmus")
  ).toBe(true);
  expect(
    returnNewCampaign(c1, "test-record", "test-cat", "another-test-litmus")
  ).toBe(true);
  expect(returnNewCampaign(c1, "test-record", "test-cat", "test-litmus")).toBe(
    false
  );
});

it("passes the nested cat include base when replaying run history", async () => {
  herdMocks.jerdAsPromise.mockResolvedValue({
    output: "Ok\n",
    dotOutputs: [],
    dotcom: "dot",
  });
  const campaign: ICampaign = new Campaign(
    "test-id",
    "test-title",
    "test-record",
    "cats/ArmARM-M.a/aarch64.cat",
    "tests/MP.litmus",
    r1
  );

  const result = await getRunResult(r1, campaign);

  expect(herdMocks.jerdAsPromise).toHaveBeenCalledWith(
    '',
    "test-cat-txt",
    "test-litmus-txt",
    "test-cfg",
    "ArmARM-M.a/",
  );
  expect(result.output.dotcom).toBe("dot");
});
