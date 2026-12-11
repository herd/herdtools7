import {
  Button,
  Checkbox,
  Loader,
  Progress,
  Tooltip,
} from "@herd/ui";
import { useEffect, useState } from "react";
import { fetch_raw } from "../../services/herd";

import "./styles.scss";

type TestTableProps = {
  litmusOptions: string[];
  runMultipleCampaigns: any;
  record: string;
};

export type TestState = "PASS" | "FAIL" | "ERROR" | "DOWNLOADING" | "LOADING" | "NONE";
type TestStats = {
  complete: number;
  passed: number;
  failed: number;
  total: number;
};

/**
 * JSX Element used to render the view used to view and execute multiple litmus tests at the same time
 * @param TestTableProps
 *
 */
export default function TestsTable({
  litmusOptions,
  runMultipleCampaigns,
  record,
}: TestTableProps) {
  const [testState, setTestState] = useState<{ [key: string]: TestState }>({});

  const [isRunButtonDisabled, setIsRunButtonDisabled] = useState<boolean>(false);
  const [isResetButtonDisabled, setIsResetButtonDisabled] = useState<boolean>(false);
  const [defaultForbiddenLitmuses, setDefaultForbiddenLitmuses] = useState<Array<string>>([]);
  const [forbiddenLitmuses, setForbiddenLitmuses] = useState<Array<string>>([]);

  const getDefaultLitmusForbiddenStatus = async () => {
    const kindsFile = await fetch_raw(`catalogue/${record}/tests/kinds.txt`).catch(() => undefined);

    if (!kindsFile) {
      return [];
    }

    const forbiddenStatusRe = kindsFile.matchAll(/^([\w\+\.-]+)\W+(\w+)$/gm);

    const forbiddenStatus = Array.from(forbiddenStatusRe).map((match) => ({
      litmus: "tests/" + match[1] + ".litmus",
      status: match[2],
    }));

    return forbiddenStatus.filter((s) => s.status === "Forbidden").map((s) => s.litmus);
  };

  /**
   *  Keep track of test stats rather than recalculating them each time
   */
  const [testStats, setTestStats] = useState<TestStats>({
    complete: 0,
    passed: 0,
    failed: 0,
    total: 0,
  });

  const [cancelRun, setCancelRun] = useState<(() => void) | undefined>(undefined);

  const resetTestStats = () => {
    setTestState({});
    setTestStats({ complete: 0, passed: 0, failed: 0, total: litmusOptions?.length || 0 });
  };

  const clearLoadingTestStates = () => {
    setTestState((previousTestState) =>
      Object.fromEntries(
        Object.entries(previousTestState).map(([test, state]) => [
          test,
          state === "DOWNLOADING" || state === "LOADING" ? "NONE" : state,
        ]),
      ),
    );
  };

  useEffect(() => {
    resetTestStats();
    // cancel run on cleanup
    return () => {
      if (cancelRun !== undefined) cancelRun();
    };
  }, [litmusOptions]);

  useEffect(() => {
    let cancelled = false;

    setDefaultForbiddenLitmuses([]);
    setForbiddenLitmuses([]);

    void getDefaultLitmusForbiddenStatus().then((defaultForbiddenStatus) => {
      if (!cancelled) {
        setDefaultForbiddenLitmuses(defaultForbiddenStatus);
        setForbiddenLitmuses(defaultForbiddenStatus);
      }
    });

    return () => {
      cancelled = true;
    };
  }, [record]);

  const getStateWithForbidden = (litmus: string) => {
    return translateStateWithForbidden(litmus, testState[litmus]);
  };

  const translateStateWithForbidden = (litmus: string, state: TestState) => {
    const forbidden = forbiddenLitmuses.includes(litmus);
    if (!forbidden) {
      return state;
    }
    if (state === "PASS") {
      return "FAIL";
    } else if (state === "FAIL") {
      return "PASS";
    }
    return state;
  };

  /**
   * Function to update the list of forbidden litmuses
   * @param litmus The name of the litmus that has been set forbidden / non-forbidden
   */
  const updateForbiddenLitmuses = (litmus: string) => (evt: { evt: Event; checked: boolean }) => {
    if (getStateWithForbidden(litmus) === "PASS") {
      setTestStats((prevTestStats) => ({
        ...prevTestStats,
        failed: prevTestStats.failed + 1,
        passed: prevTestStats.passed - 1,
      }));
    }

    if (getStateWithForbidden(litmus) === "FAIL") {
      setTestStats((prevTestStats) => ({
        ...prevTestStats,
        failed: prevTestStats.failed - 1,
        passed: prevTestStats.passed + 1,
      }));
    }

    if (evt.checked) {
      // add to forbidden litmuses
      setForbiddenLitmuses((old) => [...old, litmus]);
    } else {
      // remove from forbidden litmuses
      setForbiddenLitmuses((old) => old.filter((elem) => elem !== litmus));
    }
  };

  const updateLitmusTestState = (litmus: string, state: TestState) => {
    if (translateStateWithForbidden(litmus, state) === "PASS") {
      setTestStats((prevTestStats) => ({
        ...prevTestStats,
        complete: prevTestStats.complete + 1,
        passed: prevTestStats.passed + 1,
      }));
    }
    if (state === "ERROR" || translateStateWithForbidden(litmus, state) === "FAIL") {
      setTestStats((prevTestStats) => ({
        ...prevTestStats,
        complete: prevTestStats.complete + 1,
        failed: prevTestStats.failed + 1,
      }));
    }
    setTestState((prevTestState) => ({ ...prevTestState, [litmus]: state }));
  };

  const renderTestState = (testName: string) => {
    const state = getStateWithForbidden(testName);
    if (state === undefined || state === "NONE") {
      return <td className="run-all__result run-all__result--not-run">NOT RUN</td>;
    }
    if (state === "DOWNLOADING" || state === "LOADING") {
      return (
        <td className="run-all__result">
          <Loader></Loader>
        </td>
      );
    }
    if (state === "PASS") {
      return (
        <td className="run-all__result run-all__result--pass">
          <span aria-hidden="true" className="fa-solid fa-check"></span> PASS
        </td>
      );
    }
    if (state === "FAIL" || state === "ERROR") {
      return (
        <td className="run-all__result run-all__result--fail">
          <span aria-hidden="true" className="fa-solid fa-xmark"></span> {state}
        </td>
      );
    }
    return <td className="run-all__result">{state}</td>;
  };

  return (
    <div className="run-all">
      <div className="run-all__controls u-display-flex u-justify-content-center u-justify-content-between u-padding-1 u-flex-wrap u-gap-1/2">
        <div className="u-display-flex u-gap-1">
          <Button
            size="small"
            disabled={isRunButtonDisabled}
            onClick={async () => {
              const testsToRun = litmusOptions;
              setIsResetButtonDisabled(true);
              setIsRunButtonDisabled(true);
              resetTestStats();

              // This lets the state update before the function call
              await new Promise((resolve) => setTimeout(resolve, 100));

              const runner = runMultipleCampaigns(testsToRun, updateLitmusTestState);

              setCancelRun(() => () => {
                runner.cancel();
              });
              await runner.promise;

              setCancelRun(undefined);

              setIsResetButtonDisabled(false);
              setIsRunButtonDisabled(false);
            }}
            data-testid="run-all-run-button"
          >
            <span>
              <span className="u-flex u-align-items-center u-gap-1/2">
                <span className="fa-solid fa-play"></span> Run Tests
              </span>
            </span>
          </Button>
          <Button
            size="small"
            disabled={cancelRun === undefined}
            onClick={() => {
              cancelRun?.();
              clearLoadingTestStates();
              setCancelRun(undefined);
            }}
            data-testid="run-all-cancel-button"
          >
            <span>
              <span className="u-flex u-align-items-center u-gap-1/2">
                <span className="fa-solid fa-stop"></span> Cancel
              </span>
            </span>
          </Button>
        </div>
        <Button
          size="small"
          disabled={isResetButtonDisabled}
          onClick={() => {
            resetTestStats();
            setForbiddenLitmuses([...defaultForbiddenLitmuses]);
          }}
        >
          <span>
            <span className="u-flex u-align-items-center u-gap-1/2">
              <span className="fa-solid fa-undo"></span> Reset
            </span>
          </span>
        </Button>
      </div>
      <div className="run-all__table-frame">
        <table className="run-all__table c-table is-striped">
          <thead>
            <tr>
              <th className="run-all__test" scope="col">
                Test
              </th>
              <th aria-label="Forbidden" className="run-all__forbidden" scope="col">
                <span className="run-all__forbidden-heading">
                  Forbidden
                  <Tooltip
                    alignment="end"
                    className="run-all__forbidden-tooltip"
                    contentWidth="280px"
                    iconVariant="secondary"
                    openOnHover={true}
                    position="bottom"
                    srLabel="More information about forbidden tests"
                    text="All tests run. Mark a test as Forbidden when its outcome is expected not to be allowed; Forbidden tests invert PASS and FAIL. Execution errors always count as failed tests."
                  />
                </span>
              </th>
              <th className="run-all__result" scope="col">
                Result
              </th>
            </tr>
          </thead>
          <tbody className="run-all__table-scroll">
            {litmusOptions?.map((item, index) => (
              <tr key={"tableItem" + index}>
                <td className="run-all__test">{item}</td>
                <td className="run-all__forbidden">
                  <Checkbox
                    className="run-all__forbidden-checkbox"
                    name={item}
                    checkToggleHandler={updateForbiddenLitmuses(`${item}`)}
                    checked={forbiddenLitmuses.indexOf(item) !== -1}
                    srLabel={`Mark ${item} as forbidden`}
                  />
                </td>
                {renderTestState(item)}
              </tr>
            ))}
          </tbody>
        </table>
      </div>
      <div className="run-all__summary u-padding-1">
        <div className="run-all__progress">
          <Progress
            value={testStats.complete}
            max={testStats.total}
            srLabel={`Test run progress: ${testStats.complete} of ${testStats.total} complete`}
          ></Progress>
          <div aria-hidden="true" className="run-all__progress-segments">
            <span
              className="run-all__progress-segment run-all__progress-segment--pass"
              style={{
                width: `${testStats.total === 0 ? 0 : (testStats.passed / testStats.total) * 100}%`,
              }}
            />
            <span
              className="run-all__progress-segment run-all__progress-segment--fail"
              style={{
                width: `${testStats.total === 0 ? 0 : (testStats.failed / testStats.total) * 100}%`,
              }}
            />
          </div>
        </div>
        <div className="run-all__summary-stats">
          <span>
            Completed: <strong>{testStats.complete}/{testStats.total}</strong>
          </span>
          <span className="run-all__summary-stat--pass">
            Passed: <strong>{testStats.passed}</strong>
          </span>
          <span className="run-all__summary-stat--fail">
            Failed: <strong>{testStats.failed}</strong>
          </span>
        </div>
      </div>
    </div>
  );
}
