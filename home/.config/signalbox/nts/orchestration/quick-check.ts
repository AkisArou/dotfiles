// The quick check of a commit its worker reports ready: scripts/quick.sh in the task's
// tree, the repository's own cheap checks, 15 to 20 s. The landing runs them too; here a
// failure comes back before anyone reads the change or it waits in the queue.
//
// It runs in a unit of its own, nts-quick-<issue>, through nts's admit.ts: its memory
// counts as a job in the machine's line at an agent's rank, never as the host's, and
// admit.ts runs it again when the machine evicts it. What git answers at once (the tree is
// clean, and at the commit) is asked before it waits in the line, and again in its turn.
// A check that is cancelled stops its unit by name. A host restart adopts nothing: the
// check runs again, and stops a unit the last host left first. It is short, and what it
// had checked is in no store.
import { execFile } from "node:child_process";
import { dirname } from "node:path";
import { fileURLToPath } from "node:url";
import type { CheckResult } from "@signalbox/kit/orchestration/task-parts";
import { pinnedNode } from "../status/commands.ts";

const SCRIPT = fileURLToPath(new URL("../scripts/quick.sh", import.meta.url));

/** timeout's exit codes when it stopped the script at its bound (KILL: it ignored TERM). */
const TIMED_OUT = [124, 137];

/**
 * What admit.ts runs: the script under its time bound, between two lines of our own. The
 * last one is the verdict, so an exit status of systemd-run's or admit.ts's is never read
 * as the script's. It also counts the processes the kernel's OOM killer took from this
 * run's cgroup, since a check killed so exits like one that failed.
 */
const START = "quick-check: start";
const VERDICT = /\nquick-check: exit (\d+), oom kills (-?\d+)\n$/;
const RUN = `
events=/sys/fs/cgroup$(cut -d: -f3- /proc/self/cgroup)/memory.events
kills() { n=$(awk '$1 == "oom_kill" { print $2 }' "$events" 2>/dev/null); echo "\${n:-0}"; }
before=$(kills)
echo "${START}"
timeout --kill-after=10 "$1" bash "$2" "$3" 2>&1
code=$?
printf '\\nquick-check: exit %d, oom kills %d\\n' "$code" "$(($(kills) - before))"
exit "$code"`;

/** The variables the unit takes from the host; the rest are the user manager's. */
const PASSED = ["LANG", "JAVA_HOME", "JDK_HOME", "XDG_CACHE_HOME"];

export interface Ran {
  /** Null when a signal ended it. */
  readonly code: number | null;
  readonly stdout: string;
  readonly stderr: string;
}
/** Runs a program to its end, whatever its status; `signal` ends it early. */
export type RunProgram = (
  file: string,
  args: readonly string[],
  options: { readonly cwd: string; readonly signal?: AbortSignal },
) => Promise<Ran>;

const runProgram: RunProgram = (file, args, { cwd, signal }) =>
  new Promise((resolve, reject) =>
    execFile(
      file,
      [...args],
      { cwd, maxBuffer: 16 * 1024 * 1024, ...(signal ? { signal } : {}) },
      (error, stdout, stderr) => {
        const code = error ? error.code : 0;
        // Not started at all; one that was stopped or said too much has no verdict to read.
        if (typeof code === "string" && !signal?.aborted && !stdout) reject(error!);
        else resolve({ code: typeof code === "number" ? code : null, stdout, stderr });
      },
    ),
  );

/** The end of what admit.ts and systemd-run said, for the reader of a fault. */
const said = (ran: Ran) => ran.stderr.trim().split("\n").slice(-8).join("\n");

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
  const unit = `nts-quick-${issue}.service`;
  // Nothing to stop is an exit status of systemctl's, which nobody needs to know.
  const stop = (...options: string[]) =>
    run("systemctl", ["--user", "stop", ...options, unit], { cwd: tree });
  // The tree's own Node leads PATH: the host runs on another.
  const node = await pinnedNode(tree);
  signal.throwIfAborted();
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
  // One a host before this one left running: a unit's name is taken until it is gone.
  await stop();
  signal.throwIfAborted();
  const ran = await run(
    "systemd-run",
    [
      ...["--user", "--wait", "--pipe", "--collect", "--quiet", "--expand-environment=no"],
      `--unit=${unit}`,
      `--description=quick check of #${issue}`,
      `--working-directory=${tree}`,
      `--setenv=PATH=${dirname(node)}:${process.env.PATH ?? ""}`,
      ...PASSED.filter((name) => process.env[name]).map((name) => `--setenv=${name}`),
      "--",
      ...[node, "tooling/gate/admit.ts", "--key", "quick-check", "--priority", "agent"],
      ...["--what", `${issue} quick check`, "--"],
      ...["bash", "-c", RUN, "quick-check", String(seconds), SCRIPT, commit],
    ],
    { cwd: tree, signal },
  );
  const verdict = signal.aborted ? null : VERDICT.exec(ran.stdout);
  if (!verdict) {
    // Ending systemd-run ends nothing of its unit. This one may be stopping with the host,
    // so it does not wait; whoever checks the issue next does.
    await stop("--no-block");
    signal.throwIfAborted();
    throw new Error(
      `the quick check of ${commit} did not run to its end in ${unit} (${ran.code === null ? "stopped" : `exit ${ran.code}`}): ${said(ran) || "it said nothing"}`,
    );
  }
  // An evicted run's output comes before that of the run in its place.
  const output = ran.stdout
    .slice(ran.stdout.lastIndexOf(`${START}\n`) + START.length + 1, verdict.index)
    .trim();
  const [code, kills] = [Number(verdict[1]), Number(verdict[2])];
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
