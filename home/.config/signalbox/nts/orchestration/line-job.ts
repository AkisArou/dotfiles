// A job of the machine's line, in a unit of its own: nts's admit.ts gives it its turn, its
// memory counts there at an agent's rank and never as the host's, and admit.ts runs it
// again when the machine evicts it. One that is cancelled stops its unit by name. A host
// restart adopts nothing: whoever runs the job next stops a unit the last host left first.
import { execFile } from "node:child_process";
import { dirname } from "node:path";
import { pinnedNode } from "../status/commands.ts";

/**
 * What admit.ts runs: the command under its time bound, between two lines of our own. The
 * last one is the verdict, so an exit status of systemd-run's or admit.ts's is never read
 * as the command's. It also counts the processes the kernel's OOM killer took from this
 * run's cgroup, since a check killed so exits like one that failed.
 */
const RUN = `
name=$1 seconds=$2; shift 2
events=/sys/fs/cgroup$(cut -d: -f3- /proc/self/cgroup)/memory.events
kills() { n=$(awk '$1 == "oom_kill" { print $2 }' "$events" 2>/dev/null); echo "\${n:-0}"; }
before=$(kills)
echo "$name: start"
timeout --kill-after=10 "$seconds" "$@" 2>&1
code=$?
printf '\\n%s: exit %d, oom kills %d\\n' "$name" "$code" "$(($(kills) - before))"
exit "$code"`;

/** The variables the unit takes from the host; the rest are the user manager's. */
const PASSED = ["LANG", "JAVA_HOME", "JDK_HOME", "XDG_CACHE_HOME"];

/** timeout's exit codes when it stopped the command at its bound (KILL: it ignored TERM). */
export const TIMED_OUT = [124, 137];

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

export const runProgram: RunProgram = (file, args, { cwd, signal }) =>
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
export const said = (ran: Ran) => ran.stderr.trim().split("\n").slice(-8).join("\n");

export interface LineJob {
  /** Its key in the line, and the name its own two lines carry. */
  readonly name: string;
  /** The unit it runs in, whose name is taken until that unit is gone. */
  readonly unit: string;
  /** What the unit and the line show. */
  readonly what: string;
  readonly tree: string;
  readonly command: readonly string[];
  readonly seconds: number;
}

/** Stops a job's unit; without --no-block, once it has ended. One that is not there is no error. */
export const stopUnit = (run: RunProgram, unit: string, cwd: string, ...options: string[]) =>
  run("systemctl", ["--user", "stop", ...options, unit], { cwd });

/** The command's own end; a job without one (no admission, its unit stopped) is an error. */
export async function lineJob(
  { name, unit, what, tree, command, seconds }: LineJob,
  signal: AbortSignal,
  run: RunProgram = runProgram,
): Promise<{ code: number; kills: number; output: string; ran: Ran }> {
  // The tree's own Node leads PATH: the host runs on another.
  const node = await pinnedNode(tree);
  signal.throwIfAborted();
  // One a host before this one left running.
  await stopUnit(run, unit, tree);
  signal.throwIfAborted();
  const ran = await run(
    "systemd-run",
    [
      ...["--user", "--wait", "--pipe", "--collect", "--quiet", "--expand-environment=no"],
      `--unit=${unit}`,
      `--description=${what}`,
      `--working-directory=${tree}`,
      `--setenv=PATH=${dirname(node)}:${process.env.PATH ?? ""}`,
      ...PASSED.filter((variable) => process.env[variable]).map(
        (variable) => `--setenv=${variable}`,
      ),
      "--",
      ...[node, "tooling/gate/admit.ts", "--key", name, "--priority", "agent"],
      ...["--what", what, "--"],
      ...["bash", "-c", RUN, name, name, String(seconds), ...command],
    ],
    { cwd: tree, signal },
  );
  const verdict = signal.aborted
    ? null
    : new RegExp(`\\n${name}: exit (\\d+), oom kills (-?\\d+)\\n$`).exec(ran.stdout);
  if (!verdict) {
    // Ending systemd-run ends nothing of its unit. This one may be stopping with the host,
    // so it does not wait; whoever runs the job next does.
    await stopUnit(run, unit, tree, "--no-block");
    signal.throwIfAborted();
    throw new Error(
      `${what} did not run to its end in ${unit} (${ran.code === null ? "stopped" : `exit ${ran.code}`}): ${said(ran) || "it said nothing"}`,
    );
  }
  // An evicted run's output comes before that of the run in its place.
  const start = `${name}: start\n`;
  const output = ran.stdout
    .slice(ran.stdout.lastIndexOf(start) + start.length, verdict.index)
    .trim();
  return { code: Number(verdict[1]), kills: Number(verdict[2]), output, ran };
}
