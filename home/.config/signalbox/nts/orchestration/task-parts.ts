// How nts does what its tasks need (the kit's task route leaves these to it): a
// tree from its pool, the coordinator's sign-off for core paths (AGENTS.md), the
// landing check, the full check's verified, and briefs in its own terms.
import { join } from "node:path";
import { execFile } from "node:child_process";
import { setTimeout as sleep } from "node:timers/promises";
import { promisify } from "node:util";
import { latestValue, mapReadable } from "signalbox/core";
import type { Capability, Readable } from "signalbox/core";
import type { Landed, TaskParts, Undone } from "@signalbox/kit/orchestration/task-parts";
import { messageIssues } from "@signalbox/kit/orchestration/workflow";
import type { LandingStatus } from "../status/landing.ts";
import type { FullCheckStatus } from "../status/full-check.ts";
import { endStackChecks } from "./stack-records.ts";
import { landingFor, landingStatus, poolStatus, runNts, treeForIssue } from "../status/commands.ts";
import {
  joinedBrief,
  reviewerBrief,
  reviewerInstructions,
  workerBrief,
  workerInstructions,
  workerResumeBrief,
} from "./briefs.ts";

const run = promisify(execFile);

/** Labels that keep an issue from starting: the user's, or the plan's. */
const BLOCKING = ["state:needs-user", "state:held", "state:parked"];

/** Paths AGENTS.md has the coordinator read before a change is submitted. */
export const CORE_PATHS = ["compiler/", "runtime/c/", "tooling/gate/", "tooling/landing/"];

/**
 * The paths a commit changes since it left main, which a workflow's steps decide on. A
 * moved file counts at both its places: moving one out of a guarded folder changes it.
 */
export async function changedPaths(
  tree: string,
  commit: string,
  signal?: AbortSignal,
): Promise<string[]> {
  const { stdout } = await run(
    "git",
    ["--no-optional-locks", "diff", "--name-only", "--no-renames", "-z", `main...${commit}`],
    { cwd: tree, timeout: 30_000, maxBuffer: 16 * 1024 * 1024, signal },
  );
  return stdout.split("\0").filter(Boolean);
}

const failed = (what: string, result: { code: number | null; stdout: string; stderr: string }) =>
  new Error(`${what} exited ${result.code}: ${(result.stderr || result.stdout).trim()}`);

/** pool.ts's exit code when the machine cannot host another tree's build yet (EX_TEMPFAIL). */
const TEMPFAIL = 75;

/**
 * Runs a pool command, asking again while the pool says to (exit 75): the machine cannot
 * host another build yet, or a gate run or disk reclamation holds the tree. The refusal
 * changed nothing.
 */
async function askPool(
  root: string,
  args: readonly string[],
  signal: AbortSignal,
  pauseMs: number,
  timeout = 600_000,
) {
  for (;;) {
    const result = await runNts(root, ["tooling/landing/pool.ts", ...args], { signal, timeout });
    if (result.code !== TEMPFAIL) return result;
    await sleep(pauseMs, undefined, { signal });
  }
}

/** The pool tree on a branch, if any. */
const treeOn = async (root: string, branch: string, signal: AbortSignal) =>
  (await poolStatus(root, signal)).trees.find((tree) => tree.task === branch);

/** A worker returns to a kept tree (#884): its build output is the task's again. */
export async function attach(
  root: string,
  branch: string,
  signal: AbortSignal,
  pauseMs = 30_000,
): Promise<void> {
  const result = await askPool(root, ["attach", branch], signal, pauseMs);
  if (result.code !== 0) throw failed(`pool.ts attach ${branch}`, result);
}

/** The pool tree holding issue N's branch, if any. */
async function held(root: string, issue: number, signal: AbortSignal) {
  const tree = treeForIssue(await poolStatus(root, signal), issue);
  return tree && { path: tree.path, branch: tree.task! };
}

/** A tree for issue N from the pool, at the newest main on its branch. */
export async function take(
  root: string,
  issue: number,
  signal: AbortSignal,
  pauseMs = 30_000,
): Promise<{ path: string; branch: string }> {
  const taken = await askPool(root, ["take", "--issue", String(issue)], signal, pauseMs);
  const tree = await held(root, issue, signal);
  if (!tree) throw failed("pool.ts take", taken);
  return tree;
}

/**
 * No worker works in a kept tree any more (#884): the pool may reclaim its build output
 * under disk pressure. The pool owns when that is safe (#1066): it detaches the tree at
 * once, or records a durable detach-pending request that its upkeep completes once no
 * process, unit, build claim or resource lock uses it (a worker's own nts-<N>-* unit can
 * outlive its pane), and a resume replaces the request. Either way it exits 0. A nonzero
 * exit, when it could do neither, is the task's fault, named.
 */
export async function detach(
  root: string,
  branch: string,
  signal: AbortSignal,
  pauseMs = 30_000,
): Promise<void> {
  const result = await askPool(root, ["detach", branch], signal, pauseMs, 120_000);
  if (result.code === 0) return;
  // A tree the pool reset once its change landed holds the branch no more: nothing is
  // left to detach (detach is idempotent). The pool's own status says so, not its words.
  if (!(await treeOn(root, branch, signal))) return;
  throw failed(`pool.ts detach ${branch}`, result);
}

/**
 * Gives back the tree of a task whose change landed. The landing does it for a change that
 * landed as it was submitted. A stack's member landed as its replay, which the landing
 * cannot tell is this branch's, so its tree still holds the branch here. The branch goes
 * too once main has every commit of it; one with more stays, as the landing leaves it. A
 * tree with uncommitted changes, or still in use, stays as a withdrawn task's does.
 */
export async function release(
  root: string,
  { path, branch }: { readonly path: string; readonly branch: string },
  signal: AbortSignal,
  pauseMs = 30_000,
): Promise<void> {
  // "landed": the pool's upkeep resets it once nothing uses it.
  if ((await treeOn(root, branch, signal))?.state !== "held") return;
  const git = async (...args: string[]) =>
    (await run("git", ["--no-optional-locks", ...args], { cwd: path, timeout: 60_000, signal }))
      .stdout;
  if (!(await git("status", "--porcelain"))) {
    const more = /^\+/m.test(await git("cherry", "refs/heads/main", `refs/heads/${branch}`));
    const given = await askPool(
      root,
      ["give", branch, ...(more ? [] : ["--discard"])],
      signal,
      pauseMs,
    );
    if (given.code === 0) return;
  }
  await detach(root, branch, signal, pauseMs);
}

/** A stack's own branch, which names it in the pool's status: no issue's, so no task's tree is it. */
const stackBranch = (id: string) => `stack-${id}`;

/** A stack's tree, on its own branch: the same one each time it is asked, until released. */
export async function stackTree(
  root: string,
  id: string,
  signal: AbortSignal,
  pauseMs = 30_000,
): Promise<{ path: string; branch: string }> {
  const branch = stackBranch(id);
  const taken = await askPool(root, ["take", branch], signal, pauseMs);
  const tree = await treeOn(root, branch, signal);
  if (!tree) throw failed(`pool.ts take ${branch}`, taken);
  return { path: tree.path, branch };
}

/**
 * Gives a stack's tree back, with its own branch and the replays on it: its members' commits
 * are on their own branches, which nothing here names. A stack that holds no tree is done.
 */
export async function releaseStackTree(
  root: string,
  id: string,
  signal: AbortSignal,
  pauseMs = 30_000,
): Promise<void> {
  const branch = stackBranch(id);
  if (!(await treeOn(root, branch, signal))) return;
  const given = await askPool(root, ["give", branch, "--discard"], signal, pauseMs);
  if (given.code !== 0 && (await treeOn(root, branch, signal)))
    throw failed(`pool.ts give ${branch}`, given);
}

/** git revert's message line naming the commit it reverts, which the full check's reverts keep. */
const REVERTS = /^This reverts commit ([0-9a-f]{40})\b/gm;

/**
 * What took a landed change back off main, or undefined: each commit on main after it that
 * reverts one of its commits, and stands (it is not reverted in turn: a revert reverted
 * back puts the change on main again). The words tell the worker which, why, and how to
 * bring the change back; the issues are those the reverted commits name (Fixes #N, Part of
 * #N), which the full check reopens and the task builds again.
 */
export async function revertedOnMain(
  root: string,
  landed: Landed,
  main: string,
  signal?: AbortSignal,
): Promise<Undone | undefined> {
  const git = async (args: string[]) =>
    (
      await run("git", ["--no-optional-locks", ...args], {
        cwd: root,
        timeout: 30_000,
        maxBuffer: 64 * 1024 * 1024,
        signal,
      })
    ).stdout;
  const own = landed.base
    ? (await git(["rev-list", `${landed.base}..${landed.tip}`])).split("\n").filter(Boolean)
    : [landed.tip];
  // Each reverted commit, and the commits on main after the change that revert it.
  const reverts = new Map<string, { commit: string; message: string }[]>();
  const log = await git([
    "log",
    "--format=%H%x00%B%x1e",
    "--fixed-strings",
    "--grep=This reverts commit ",
    `${landed.tip}..${main}`,
  ]);
  for (const entry of log.split("\x1e")) {
    const [commit, message] = entry.replace(/^\n/, "").split("\0");
    if (!commit || message === undefined) continue;
    for (const [, reverted] of message.matchAll(REVERTS))
      reverts.set(reverted!, [...(reverts.get(reverted!) ?? []), { commit, message }]);
  }
  const standing = (commit: string): { commit: string; message: string } | undefined =>
    (reverts.get(commit) ?? []).find((revert) => !standing(revert.commit));
  const taken = own.flatMap((commit) => {
    const revert = standing(commit);
    return revert ? [{ commit, revert }] : [];
  });
  if (!taken.length) return undefined;
  const range = landed.base
    ? `${landed.base.slice(0, 12)}..${landed.tip.slice(0, 12)}`
    : landed.tip.slice(0, 12);
  const issues = new Set<number>();
  for (const { commit } of taken) {
    const { closes, partOf } = messageIssues(await git(["log", "-1", "--format=%B", commit]));
    for (const issue of [...closes, ...partOf]) issues.add(issue);
  }
  return {
    undone: taken
      .map(({ commit, revert }) =>
        [
          `${revert.commit.slice(0, 12)} on main reverts ${commit.slice(0, 12)}, from this task's landing (${range}). Its message:`,
          revert.message.trim(),
          `To bring the change back onto your branch: git revert --no-edit ${revert.commit.slice(0, 12)}.`,
        ].join("\n"),
      )
      .join("\n\n"),
    issues: [...issues],
  };
}

export function ntsTaskParts(options: {
  readonly root: string;
  readonly landing: Capability<Readable<LandingStatus>>;
  readonly fullCheck: Capability<Readable<FullCheckStatus>>;
}): TaskParts {
  const { root } = options;
  return {
    blocked(issue) {
      const label = issue.labels.find((name) => BLOCKING.includes(name));
      if (label) return `Issue #${issue.number} is ${label}`;
      if (!issue.labels.includes("task")) return `Issue #${issue.number} is not a task issue`;
      return undefined;
    },
    workspace: {
      find: (issue, signal) => held(root, issue, signal),
      take: (issue, signal) => take(root, issue, signal),
      release: (workspace, signal) => release(root, workspace, signal),
      detach: (workspace, signal) => detach(root, workspace.branch, signal),
      attach: (workspace, signal) => attach(root, workspace.branch, signal),
    },
    stacks: {
      workspace: (id, signal) => stackTree(root, id, signal),
      async release(id, signal) {
        await endStackChecks(id, root);
        await releaseStackTree(root, id, signal);
      },
    },
    changes: changedPaths,
    // The core paths a commit changes since it left main.
    signoff: async (tree, commit) =>
      (await changedPaths(tree, commit)).filter((path) =>
        CORE_PATHS.some((prefix) => path.startsWith(prefix)),
      ),
    landing: {
      requires: [options.landing],
      view: (get) =>
        mapReadable(get(options.landing), (status) => ({
          main: status.main.commit,
          answers: status.recent.map((answer) => ({
            id: answer.id,
            commit: answer.sha,
            state: answer.state,
            message: answer.message,
            at: Date.parse(answer.at),
            run: answer.run,
            ...(answer.state === "landed" && answer.tip
              ? { landed: { base: answer.base, tip: answer.tip } }
              : {}),
          })),
        })),
      async pending(commit, signal) {
        const found = landingFor(await landingStatus(root, signal), commit);
        return Boolean(found.checking || found.waiting || found.held);
      },
      // main's check.ts, run from the task's tree: a tree older than an option would ignore it.
      async submit(tree, commit, signal, submission) {
        // A stack's member is submitted from the checkout, not from the stack's tree: the
        // landing would take that one's branch for the last member's own and reset the tree
        // under a stack that may still hold others.
        const { stack } = submission ?? {};
        const queued = await runNts(
          stack ? root : tree,
          [
            join(root, "tooling/landing/check.ts"),
            commit,
            "--no-wait",
            ...(submission?.alone ? ["--alone"] : []),
            // The branch keeps its first lead's number when that issue leaves the task: the
            // landing would close it. The lead now is the one to name.
            ...(submission ? ["--issue", String(submission.lead)] : []),
            ...(stack?.after ? ["--after", stack.after.commit] : []),
          ],
          { signal, timeout: 300_000 },
        );
        if (queued.code !== 0) throw failed(`check.ts ${commit}`, queued);
      },
      async withdraw(commit, signal) {
        const withdrawn = await runNts(root, ["tooling/landing/check.ts", "withdraw", commit], {
          signal,
          timeout: 120_000,
        });
        if (withdrawn.code !== 0) throw failed(`check.ts withdraw ${commit}`, withdrawn);
      },
    },
    // A landed change is done once the full check's verified contains it, and undone once
    // main reverts one of its commits: the full check reverts the first red commit it finds
    // (AGENTS.md, Landing), and the task builds it again. The tasks wake on main's moves too.
    verification: {
      requires: [options.fullCheck, options.landing],
      watched: (get) => mapReadable(get(options.fullCheck), (status) => status.verified.commit),
      async check(get, landed, signal) {
        const main = latestValue(get(options.landing))?.main.commit;
        if (!main) return "Waiting for the landing status";
        const undone = await revertedOnMain(root, landed, main, signal);
        if (undone) return undone;
        const verified = latestValue(get(options.fullCheck))?.verified.commit;
        if (!verified) return "Waiting for the full check to verify the landing";
        const contained = await run(
          "git",
          ["--no-optional-locks", "merge-base", "--is-ancestor", landed.tip, verified],
          { cwd: root, timeout: 30_000, signal },
        ).then(
          () => true,
          () => false,
        );
        return contained || `Waiting for verified to reach ${landed.tip.slice(0, 12)}`;
      },
    },
    briefs: {
      workerInstructions,
      reviewerInstructions,
      worker: workerBrief,
      workerResume: workerResumeBrief,
      reviewer: reviewerBrief,
      joined: joinedBrief,
      approved: (notes) =>
        `Design approved. ${notes}\nBuild it, prove it (focused tests; inner.ts --no-agree only for a change to compiler/, runtime/, tests/, Cargo or a Rust crate, while a tooling-TypeScript or docs change proves with its focused tests, the landing check running its tree checks and owed tooling tests; and your card's proof), commit, then report_ready. The landing service runs the landing check; to diagnose a landing it refused, rerun its failing step with check.ts rerun <id> --step <name>.`,
    },
  };
}
