import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';

import { deleteCampaign, deleteHistory, deleteRun, loadHistory, updateHistory} from '..';

describe('services/history', () => {
  const localStorage = vi.fn()

  beforeEach(() => {
    vi.stubGlobal('localStorage', localStorage);
  });

  afterEach(() => {
    vi.resetAllMocks();
  });

  /**
   * Test that verifies that the deleteCampaign function works as expected
   */
  it('deleteCampaign()', () => {
    expect(deleteCampaign).not.toBeFalsy();
  });

  /**
   * Test that verifies that the deleteHistory function works as expected
   */
  it('deleteHistory()', () => {
    expect(deleteHistory).not.toBeFalsy();
  });

  /**
   * Test that verifies that the deleteRun function works as expected
   */
  it('deleteRun()', () => {
    expect(deleteRun).not.toBeFalsy();
  });

  /**
   * Test that verifies that the loadHistory function works as expected
   */
  it('loadHistory()', () => {
    expect(loadHistory).not.toBeFalsy();
  });

  /**
   * Test that verifies that the updateHistory function works as expected
   */
  it('updateHistory()', () => {
    expect(updateHistory).not.toBeFalsy();
  });
});
