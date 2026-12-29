// The stack check of compiler work: one set of conformance records, test262's and the
// TypeScript suite's, of the stack's tip, for every member at once. The laptops measure
// them (the coordinator's macbook-records.sh), against the records in the commit itself.
//
// A set is known there by the stack, its attempt, the commit and the suite, so asking for
// one again never starts a second: a host that restarts asks how its set stands and waits
// on. A laptop that is away, or steps that were evicted or never measured, are no verdict:
// the check is unfinished, the kit runs it again, and only the steps without a verdict are
// measured then. The kit tells the coordinator of a check that keeps failing to finish.
//
// Red names no culprit. A lost case is only known to be lost at the tip; which member lost
// it takes the case's outcome on each member's own compiler, and the coordinator decides.
import { existsSync, readFileSync } from "node:fs";
import { homedir } from "node:os";
import { join } from "node:path";
import { setTimeout as sleep } from "node:timers/promises";
import type { StackContext, StackResult } from "@signalbox/kit/orchestration/workflow";
import { lineJob, runProgram, said, stopUnit, TIMED_OUT } from "./line-job.ts";
import type { RunProgram } from "./line-job.ts";

const SCRIPT = join(homedir(), ".cache/nts-scratch/coordinator/macbook-records.sh");
const SUITES = ["test262", "typescript"] as const;
type Suite = (typeof SUITES)[number];

interface SetStatus {
  readonly state: "waiting" | "running" | "done" | "unfinished" | "unknown";
  readonly why?: string | null;
}
interface SetResult {
  readonly ok: boolean;
  readonly logs: string;
  readonly steps: readonly {
    readonly name: string;
    readonly verdict: "passed" | "lost" | "not-measured" | "evicted";
    readonly changed: number;
    readonly regressed: number;
    readonly missing: number;
    /** Every lost case, a line each: its kind, a tab, the case and what became of it. */
    readonly lost: string | null;
  }[];
}

/** Whether a path can change what a record says: not a page, nor tooling that is not built in. */
const recorded = (path: string) => !/^docs\/|\.md$|^tooling\/.*\.(ts|mjs|sh|json)$/.test(path);
/** Whether a path that owes records owes the JVM's: every one but C's and LLVM's own code. */
const reachesJvm = (path: string) =>
  recorded(path) && !/^(compiler\/codegen\/(c|llvm)|runtime\/c)\//.test(path);

const buildUnit = (stack: string) => `nts-stack-${stack}.service`;

/** The first lost cases of a step, and where every one is. */
function lostCases(step: SetResult["steps"][number]): string {
  const counts = `${step.name}: ${step.regressed} regressed, ${step.changed} changed, ${step.missing} missing`;
  if (!step.lost) return counts;
  const lines = existsSync(step.lost)
    ? readFileSync(step.lost, "utf8").split("\n").filter(Boolean)
    : [];
  return [
    `${counts}; every case: ${step.lost}`,
    ...lines.slice(0, 10).map((line) => `  ${line.slice(0, 300)}`),
  ].join("\n");
}

export interface RecordsOptions {
  readonly script?: string;
  readonly run?: RunProgram;
  readonly pauseMs?: number;
  readonly buildSeconds?: number;
}

export function stackRecords(options: RecordsOptions = {}) {
  const { script = SCRIPT, run = runProgram, pauseMs = 60_000, buildSeconds = 3600 } = options;
  return async (stack: StackContext): Promise<StackResult> => {
    const { id, attempt, tip, tree, signal } = stack;
    const paths = stack.changes.flatMap((change) => change.paths);
    if (!paths.some(recorded))
      return { ok: true, output: "No member changes what a conformance record depends on." };

    /** One call to the laptops' script. Any failure is a throw: the check is unfinished. */
    async function ask<T>(verb: string, suite: Suite, ...more: string[]): Promise<T> {
      const key = ["--stack", id, "--attempt", String(attempt), "--commit", tip, "--suite", suite];
      const ran = await run(script, [verb, ...key, ...more], { cwd: tree, signal });
      signal.throwIfAborted();
      if (ran.code !== 0)
        throw new Error(
          `the laptops' ${verb} of ${suite} ${ran.code === 2 ? "was refused" : `failed (${ran.code === null ? "stopped" : `exit ${ran.code}`})`}: ${said(ran) || "it said nothing"}`,
        );
      return JSON.parse(ran.stdout) as T;
    }
    const states = () => Promise.all(SUITES.map((suite) => ask<SetStatus>("status", suite)));

    let built = false;
    for (const [at, { state }] of (await states()).entries()) {
      if (state !== "unknown" && state !== "unfinished") continue;
      // A set that was submitted keeps its compiler; only a new one needs the tip's.
      if (state === "unknown" && !built) {
        const job = await lineJob(
          {
            name: "stack-build",
            unit: buildUnit(id),
            what: `stack ${id.slice(0, 8)} build of ${tip.slice(0, 12)}`,
            tree,
            command: ["cargo", "build", "--release"],
            seconds: buildSeconds,
          },
          signal,
          run,
        );
        if (job.kills > 0 || TIMED_OUT.includes(job.code))
          throw new Error(
            `the build of ${tip} was ${job.kills > 0 ? "killed: the machine ran out of memory" : `stopped after ${buildSeconds} s`}`,
          );
        if (job.code !== 0)
          return { ok: false, output: `The stack's tip ${tip} does not build:\n${job.output}` };
        built = true;
      }
      const suite = SUITES[at]!;
      // Naming one backend means exactly those named; none is C and LLVM.
      const backends = suite === "typescript" && paths.some(reachesJvm) ? ["c", "llvm", "jvm"] : [];
      await ask(
        "submit",
        suite,
        ...["--kind", "stack", "--tree", tree, "--binary", join(tree, "target/release/nts")],
        ...backends.flatMap((backend) => ["--backend", backend]),
      );
    }

    let sets = await states();
    while (sets.some(({ state }) => state === "waiting" || state === "running")) {
      await sleep(pauseMs, undefined, { signal });
      sets = await states();
    }
    const gone = sets.findIndex(({ state }) => state === "unknown");
    if (gone >= 0) throw new Error(`the laptops no longer know the ${SUITES[gone]} set of ${tip}`);

    const results = await Promise.all(SUITES.map((suite) => ask<SetResult>("result", suite)));
    const steps = results.flatMap((result) => result.steps);
    const lost = steps.filter((step) => step.verdict === "lost");
    const open = steps.filter(
      (step) => step.verdict === "not-measured" || step.verdict === "evicted",
    );
    const unmeasured = open.map((step) => `${step.name} (${step.verdict})`).join(", ");
    // A lost case is lost whatever the steps still to be measured would say.
    if (lost.length)
      return {
        ok: false,
        output: [
          `${tip} is worse than the records in it:`,
          ...lost.map(lostCases),
          ...(unmeasured ? [`Without a verdict: ${unmeasured}`] : []),
          `Its members, in order: ${stack.changes.map((change) => `#${change.issue} at ${change.commit.slice(0, 12)}`).join(", ")}. None is blamed: which one lost a case takes that case's outcome on each member's own compiler.`,
        ].join("\n"),
      };
    if (results.every((result) => result.ok))
      return {
        ok: true,
        output: `${steps.length} record steps passed at ${tip}: ${steps.map((step) => step.name).join(", ")}; logs ${results.map((result) => result.logs).join(" ")}`,
      };
    const why = sets.flatMap(({ why }) => (why ? [why] : [])).join("; ");
    return {
      ok: false,
      unfinished: true,
      output: `No verdict on ${unmeasured || "the records"}${why ? `: ${why}` : ""}`,
    };
  };
}

/**
 * Ends what a stack's check may have left: its build, waited for, since the pool keeps a tree
 * in use; and its sets still waiting for a laptop. Those are only a courtesy to the line, so
 * a script that is away or refuses holds nothing up.
 */
export async function endStackChecks(
  id: string,
  cwd: string,
  { script = SCRIPT, run = runProgram }: RecordsOptions = {},
): Promise<void> {
  await stopUnit(run, buildUnit(id), cwd);
  await run(script, ["drop", "--stack", id, "--why", "the stack ended"], { cwd }).catch(
    () => undefined,
  );
}
