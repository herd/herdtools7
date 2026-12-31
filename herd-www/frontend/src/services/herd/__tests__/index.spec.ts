import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';

import { jerdIt, jerdAsPromise, fetch_json, fetch_raw } from '../index';

describe('services/herd', () => {
  const runHerdMock = vi.fn((...args: string[]) => {
    void args;
    return true;
  });
  const fetch = vi.fn()

  beforeEach(() => {
    vi.stubGlobal('runHerd', runHerdMock);
    vi.stubGlobal('fetch', fetch);
  });

  afterEach(() => {
    vi.useRealTimers();
    vi.resetAllMocks();
  });

  it('jerdIt', () => {
    jerdIt('a', 'b', 'c', 'd');
    expect(runHerdMock).toHaveBeenCalledOnce();
    expect(runHerdMock).toHaveBeenCalledWith('a', 'b', 'c', 'd', '');
  });

  it('jerdIt forwards the cat include base', () => {
    jerdIt('a', 'b', 'c', 'd', 'ArmARM-M.a/');
    expect(runHerdMock).toHaveBeenCalledWith('a', 'b', 'c', 'd', 'ArmARM-M.a/');
  });

  /*
   * Test that the fetch_raw function works - assuming that the fetch function
   * returns the correct data.
   */
  it('fetch_raw', async () => {
    fetch.mockResolvedValueOnce(
      { ok: true, text: () => new Promise((resolve) => resolve("test")) }
    )

    const test_data = fetch_raw('sample.json');
    expect(fetch).toHaveBeenCalledOnce();
    await expect(test_data).resolves.toBe("test");
  });

  /*
   * Test that the fetch_json function works - assuming that the fetch function
   * returns the correct data.
   */
  it('fetch_json', async () => {
    fetch.mockResolvedValueOnce(
      { ok: true, json: () => new Promise((resolve) => resolve({test:"test"})) }
    )

    const test_data = fetch_json('sample.json');
    expect(fetch).toHaveBeenCalledOnce();
    await expect(test_data).resolves.toEqual({test:"test"});
  });

  it.each([
    ['fetch_raw', () => fetch_raw('missing.txt')],
    ['fetch_json', () => fetch_json('missing.json')],
  ])('%s rejects unsuccessful responses with the URL and status', async (_name, request) => {
    fetch.mockResolvedValueOnce({ ok: false, status: 404, statusText: 'Not Found' });

    await expect(request()).rejects.toThrow(/missing\.(txt|json).*404/i);
  });

  it('runs jerdAsPromise calls serially', async () => {
    vi.useFakeTimers();

    let activeRuns = 0;
    let maxActiveRuns = 0;

    runHerdMock.mockImplementation((_bellStr, _catStr, litmusStr) => {
      activeRuns += 1;
      maxActiveRuns = Math.max(maxActiveRuns, activeRuns);

      setTimeout(() => {
        (window as any).herd_output(`Ok\n${litmusStr}\n`);
        activeRuns -= 1;
      }, 5);

      return true;
    });

    const firstRun = jerdAsPromise('', 'cat', 'litmus-1', 'cfg', 'ArmARM-M.a/');
    const secondRun = jerdAsPromise('', 'cat', 'litmus-2', 'cfg', 'ArmARM-M.a/');

    await Promise.resolve();

    expect(runHerdMock).toHaveBeenCalledOnce();
    expect(runHerdMock).toHaveBeenLastCalledWith('', 'cat', 'litmus-1', 'cfg', 'ArmARM-M.a/');

    await vi.advanceTimersByTimeAsync(6);

    expect(runHerdMock).toHaveBeenCalledTimes(2);
    expect(runHerdMock).toHaveBeenLastCalledWith('', 'cat', 'litmus-2', 'cfg', 'ArmARM-M.a/');

    await vi.advanceTimersByTimeAsync(6);

    await expect(firstRun).resolves.toMatchObject({output: 'Ok\nlitmus-1\n'});
    await expect(secondRun).resolves.toMatchObject({output: 'Ok\nlitmus-2\n'});
    expect(maxActiveRuns).toBe(1);
  });

  it('retains the requested layout engine and complete graphs in queued results', async () => {
    runHerdMock.mockImplementation(() => {
      const output = (window as unknown as { herd_output: (line: string) => void }).herd_output;
      for (const line of ['DOTBEGIN test\n', 'DOTCOM   dot  \n', 'digraph G {\n', 'a -> b;\n', '}\n', 'DOTEND test\n', 'Ok\n']) output(line);
      return true;
    });
    await expect(jerdAsPromise('', 'cat', 'test', 'cfg')).resolves.toMatchObject({
      dotcom: 'dot',
      dotOutputs: ['digraph G {\n  graph [ dpi = 72 ];\na -> b;\n}'],
      output: 'Ok\n',
    });
  });

  it('continues queued runs after a failure and restores the previous callbacks', async () => {
    const callbacks = window as unknown as { herd_output: (line: string) => void; herd_stderr: (line: string) => void };
    const output = vi.fn();
    const error = vi.fn();
    callbacks.herd_output = output;
    callbacks.herd_stderr = error;
    runHerdMock.mockImplementation((_bell, _cat, litmus) => {
      if (litmus === 'invalid') callbacks.herd_stderr('Invalid test');
      else callbacks.herd_output('Ok\n');
      return true;
    });

    const failed = expect(jerdAsPromise('', 'cat', 'invalid', 'cfg')).rejects.toThrow('Invalid test');
    const next = jerdAsPromise('', 'cat', 'valid', 'cfg');
    await failed;
    await expect(next).resolves.toMatchObject({ output: 'Ok\n', dotOutputs: [] });
    expect(callbacks.herd_output).toBe(output);
    expect(callbacks.herd_stderr).toBe(error);
  });
});
