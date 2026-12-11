import { JerdResult } from "../../types/jerdTypes";

/**
 * Run a campaign with a single litmus file
 * @param {string}  bellStr
 * @param {string}  catStr
 * @param {string}  litmusStr
 * @param {string}  cfgStr
 * @param {string}  catIncludeBase
 */
export function jerdIt(bellStr: string, catStr: string, litmusStr: string, cfgStr: string, catIncludeBase = '') {
  // eslint-disable-next-line  @typescript-eslint/no-explicit-any
  const win = window as any;
  win.runHerd(bellStr, catStr, litmusStr, cfgStr, catIncludeBase);
}

/**
 * Fetch a string from a given url
 * @param {string}  url
 * @returns {string} Data from fetch to URL
 */
export async function fetch_raw(url: string): Promise<string> {
  const data = await fetchResponse(url);
  return await data.text();
}

/**
 * Fetch a json object from a given url
 * @param {string}  url
 * @returns {TResponse} Object from fetch to URL
 */
export async function fetch_json<TResponse>(url: string): Promise<TResponse> {
  const response = await fetchResponse(url);
  const data = await response.json();
  return data as TResponse;
}

async function fetchResponse(url: string): Promise<Response> {
  const response = await fetch(formatURL(url), {});
  if (!response.ok) {
    throw new Error(`Failed to fetch ${url}: HTTP ${response.status} ${response.statusText}`.trim());
  }
  return response;
}

function formatURL(url: string) {
  let pathname = window.location.pathname;
  if (!pathname.endsWith("/")) {
    pathname = pathname + "/";
  }
  return window.location.origin + pathname + url;
}

let jerdPromiseQueue: Promise<void> = Promise.resolve();

/**
 * This method executes runHerd synchronously as a promise. The result of this method is a object
 * consisting of the output and dotOutputs that can be used to generate images. This method can be
 * used to execute multiple tests serially
 * @param bellStr
 * @param catStr
 * @param litmusStr
 * @param cfgStr
 * @param catIncludeBase
 * @returns
 */
export async function jerdAsPromise(bellStr: string, catStr: string, litmusStr: string, cfgStr: string, catIncludeBase = ''): Promise<JerdResult> {
  const queuedRun = jerdPromiseQueue.then(
    () => runJerdAsPromise(bellStr, catStr, litmusStr, cfgStr, catIncludeBase),
  );

  // Keep the queue fulfilled after errors; each caller still receives its result.
  jerdPromiseQueue = queuedRun.then(
    () => undefined,
    () => undefined,
  );

  return queuedRun;
}

async function runJerdAsPromise(bellStr: string, catStr: string, litmusStr: string, cfgStr: string, catIncludeBase: string ): Promise<JerdResult> {
  // eslint-disable-next-line  @typescript-eslint/no-explicit-any
  const win = window as any;
  let timer: ReturnType<typeof setTimeout>;
  let result: string = "";
  let currentDot: string | null = null;
  const dotOutputs: string[] = [];
  let dotcom: string;

  const pushCurrentDot = () => {
    if (currentDot) {
      const dot = currentDot.trim();
      if (dot !== '') dotOutputs.push(dot);
    }
  }

  const currentHerdErrHandler = win.herd_stderr;
  const currentHerdOutputHandler = win.herd_output;
  return new Promise<JerdResult>((resolve, reject) => {

    // Updating the herd callbacks so that herd outputs can be resolved
    // synchronously as a promise.
    win.herd_stderr = (err: string) => {
      reject(new Error(err));
    }

    win.herd_output = (output: string) => {
      // This timer helps us identify when a runHerd execution
      // has completed. When a runHerd is executing, this callback is
      // called multiple times. On each call the timer resets indicating that
      // more output remains. Once the runHerd execution completes, it will
      // no longer call the herd_output callback. Hence causing the timer
      // to timeout and resolve the result.
      if (timer != null) {
        clearTimeout(timer);
      }
      timer = setTimeout(() => {
        // Complete output ready
        resolve({output: result, dotOutputs, dotcom});
      }, 1);

      // Process output
      const dotEnd = output.match(/^DOTEND /);
      const dotStart = output.match(/^DOTBEGIN /);
      const dot_com = output.match(/^DOTCOM /);
      const digraph = output.match(/^digraph /);

      if (dotEnd !== null) {
        pushCurrentDot();
        currentDot = null;
      } else if (dotStart !== null) {
        pushCurrentDot();
        currentDot = '';
      } else if (dot_com != null) {
        dotcom = output.match(/^DOTCOM\s+(\w+)/)?.[1] ?? '';
      } else if (digraph !== null) {
        pushCurrentDot();
        currentDot = output;
        currentDot += '  graph [ dpi = 72 ];\n';
      } else if (currentDot !== null) {
        currentDot += output;
      } else {
        result = result + output;
      }
    };

    win.runHerd(bellStr, catStr, litmusStr, cfgStr, catIncludeBase);
  }).finally(() => {
    if (timer != null) {
      clearTimeout(timer);
    }
    // Since we have herd callbacks defined in index.tsx
    // we need them to be reset, so that there are no issues.
    win.herd_output = currentHerdOutputHandler;
    win.herd_stderr = currentHerdErrHandler;
  });
}
