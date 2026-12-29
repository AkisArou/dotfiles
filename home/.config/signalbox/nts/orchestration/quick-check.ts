// The quick check of a commit its worker reports ready: scripts/quick.sh in the task's
// tree, the repository's own cheap checks, 15 to 20 s. The landing runs them too; here a
// failure comes back before anyone reads the change or it waits in the queue.
//
// It runs in a unit of its own, nts-quick-<issue>, as a job of the machine's line
// (line-job.ts). What git answers at once (the tree is clean, and at the commit) is asked
// before it waits in the line, and again in its turn. After a host restart the check runs
// again: it is short, and what it had checked is in no store.
import { fileURLToPath } from "node:url";
import type { CheckResult } from "@signalbox/kit/orchestration/task-parts";
import { lineJob, runProgram, said, TIMED_OUT } from "./line-job.ts";
import type { RunProgram } from "./line-job.ts";

const SCRIPT = fileURLToPath(new URL("../scripts/quick.sh", import.meta.url));

/**
 * Passes or fails a commit; what stops the check from running at all (no admission, its
 * unit stopped, the machine out of memory twice) is an error, never a failure of the commit.
 */
export async function ntsQuickCheck(
  task: { readonly issue: number; readonly tree: string; readonly commit: string },
  signal: AbortSignal,
  { seconds = 300, run = runProgram }: { seconds?: number; run?: RunProgram } = {},
): Promise<CheckResult> {
  const { issue, tree, commit } = task;
  const state = await run("timeout", ["60", "bash", SCRIPT, "--state", commit], {
    cwd: tree,
    signal,
  });
  signal.throwIfAborted();
  if (state.code === 2) return { ok: false, output: `${state.stdout}${state.stderr}`.trim() };
  if (state.code !== 0)
    throw new Error(
      `the state of ${tree} could not be read (${state.code === null ? "stopped" : `exit ${state.code}`}): ${said(state) || "it said nothing"}`,
    );
  const { code, kills, output, ran } = await lineJob(
    {
      name: "quick-check",
      unit: `nts-quick-${issue}.service`,
      what: `${issue} quick check`,
      tree,
      command: ["bash", SCRIPT, commit],
      seconds,
    },
    signal,
    run,
  );
  if (code === 0) return { ok: true, output };
  if (kills > 0)
    throw new Error(
      `the machine ran out of memory during the quick check of ${commit}: ${said(ran)}\n${output}`,
    );
  if (code === 1 || code === 2) return { ok: false, output };
  if (TIMED_OUT.includes(code))
    return {
      ok: false,
      output: `${output}\nThe quick checks did not finish within ${seconds} s and were stopped. If your change is not the cause, the machine was busy: report the same commit again.`,
    };
  throw new Error(`quick.sh in ${tree} exited ${code}: ${output}`);
}
