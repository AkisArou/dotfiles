// The sprint workflow: which steps a change takes, its quick check against a stand-in
// tree, and what its agents are told.
import { test } from "node:test";
import assert from "node:assert/strict";
import { execFile } from "node:child_process";
import { access, mkdir, mkdtemp, readFile, rm, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { dirname, join } from "node:path";
import { promisify } from "node:util";
import type { Capability } from "signalbox/core";
import type { Issue } from "@signalbox/kit/shared/protocol";
import { changeOf, reviewed } from "@signalbox/kit/orchestration/workflow";
import type { StepContext, Workflow } from "@signalbox/kit/orchestration/workflow";
import { ntsConfig } from "../config.ts";
import { agentEnvironment } from "../host/agent-environment.ts";
import { firstSteps, workerBrief } from "./briefs.ts";
import { ntsQuickCheck } from "./quick-check.ts";
import { sprint, sprintReviewerInstructions, sprintWorkerInstructions } from "./sprint.ts";
import { changedPaths, CORE_PATHS, ntsTaskParts } from "./task-parts.ts";

const run = promisify(execFile);
const TASK = { issue: 900, title: "Make the thing durable", labels: ["task", "area:runtime"] };

/** The steps a change to these paths runs, in order. */
async function stepsFor(flow: Workflow, paths: readonly string[], signedOff = false) {
  const unread = {} as Capability<never>;
  const context: StepContext = {
    change: changeOf(TASK, "a".repeat(40), paths),
    tree: "/tree",
    // reviewed reads the project's own sign-off paths, answered here without a repository.
    parts: {
      ...ntsTaskParts({ root: "/root", landing: unread, fullCheck: unread }),
      signoff: async () =>
        paths.filter((path) => CORE_PATHS.some((prefix) => path.startsWith(prefix))),
    },
    signedOff,
    signal: new AbortController().signal,
  };
  const taken: string[] = [];
  for (const step of flow.steps)
    if (!step.when || (await step.when(context)) === true) taken.push(step.name);
  return taken;
}

test("a sprint change is read only where a mistake is unsafe or leaves main unprotected", async () => {
  assert.equal(sprint.design(TASK), null);
  const steps = (...paths: string[]) => stepsFor(sprint, paths);
  assert.deepEqual(await steps("compiler/core/src/lower.rs"), ["quick-check"]);
  assert.deepEqual(await steps("runtime/jvm/Strings.java", "docs/plan.md"), ["quick-check"]);
  assert.deepEqual(await steps("tooling/census/conformance262.ts"), ["quick-check"]);
  assert.deepEqual(await steps("compiler/core/src/lower.rs", "runtime/c/nts_runtime.h"), [
    "quick-check",
    "review",
  ]);
  for (const guard of ["tooling/landing/check.ts", "tooling/gate/all.sh"])
    assert.deepEqual(await steps(guard), ["quick-check", "review", "signoff"]);
  // Accepted already over the reviewer's findings: the coordinator is not asked twice.
  assert.deepEqual(await stepsFor(sprint, ["tooling/gate/all.sh"], true), [
    "quick-check",
    "review",
  ]);
});

test("reviewed keeps its path: every change reviewed, the core paths signed off", async () => {
  assert.equal(reviewed.design(TASK), "approve");
  assert.deepEqual(await stepsFor(reviewed, ["docs/plan.md"]), ["review"]);
  for (const core of ["compiler/core/src/lower.rs", "runtime/c/nts_runtime.h"])
    assert.deepEqual(await stepsFor(reviewed, [core]), ["review", "signoff"]);
});

test("the coordinator is shown the guards a change touches, or all of one it chose to read", async () => {
  const step = sprint.steps.find((each) => each.name === "signoff");
  assert.equal(step?.kind, "decide");
  if (step?.kind !== "decide") return;
  const ask = async (...paths: string[]) =>
    (await step.ask({ change: changeOf(TASK, "a", paths) } as StepContext)).paths;
  assert.deepEqual(await ask("compiler/a.rs", "tooling/gate/all.sh"), ["tooling/gate/all.sh"]);
  assert.deepEqual(await ask("compiler/a.rs", "docs/b.md"), ["compiler/a.rs", "docs/b.md"]);
});

const CHECKS = [
  "tooling/jvm/members.ts",
  "tooling/gate/rust-runtime-structure.ts",
  "tooling/gate/test-layout.ts",
  "tooling/gate/format-checks.ts",
  "tooling/bench/build-records.ts",
  "tooling/config/audit.mjs",
  "tooling/gate/test-timing.ts",
  "tooling/migrate/old-paths.ts",
  "tooling/licenses/licenses.ts",
];

/** A stand-in pool tree whose checks all pass, and its git. */
async function standInTree(t: { after(work: () => Promise<void>): void }) {
  const directory = await mkdtemp(join(tmpdir(), "nts-sprint-"));
  t.after(() => rm(directory, { recursive: true, force: true }));
  const tree = join(directory, ".cache/nts-pool/1");
  const write = async (path: string, text: string) => {
    await mkdir(dirname(join(tree, path)), { recursive: true });
    await writeFile(join(tree, path), text);
  };
  const git = async (...args: string[]) =>
    (
      await run("git", ["-c", "user.name=T", "-c", "user.email=t@example.invalid", ...args], {
        cwd: tree,
      })
    ).stdout.trim();
  const commit = async () => {
    await git("add", "-A");
    await git("commit", "-q", "-m", "change");
    return git("rev-parse", "HEAD");
  };
  for (const path of CHECKS) await write(path, "console.log('fine');\n");
  await git("init", "-q", "-b", "main");
  return { directory, tree, write, git, commit };
}

test("the quick check passes a commit, or says which check failed and why", async (t) => {
  const { directory, tree, write, commit } = await standInTree(t);
  // The script's scratch goes under the cache folder: the test's own.
  const cache = process.env.XDG_CACHE_HOME;
  process.env.XDG_CACHE_HOME = join(directory, ".cache");
  t.after(async () => {
    if (cache === undefined) delete process.env.XDG_CACHE_HOME;
    else process.env.XDG_CACHE_HOME = cache;
  });
  const { signal } = new AbortController();
  const good = await commit();
  const passed = await ntsQuickCheck(tree, good, signal);
  assert.equal(passed.ok, true, passed.output);
  assert.equal(passed.output.match(/^PASS /gm)?.length, CHECKS.length);

  await write(
    "tooling/gate/test-layout.ts",
    "console.error('tests/new.rs joins no harness'); process.exit(1);\n",
  );
  const loose = await ntsQuickCheck(tree, good, signal);
  assert.deepEqual(loose, { ok: false, output: "uncommitted changes: commit first" });
  const bad = await commit();
  const failed = await ntsQuickCheck(tree, bad, signal);
  assert.equal(failed.ok, false);
  assert.match(failed.output, /^FAIL test-layout\ntests\/new\.rs joins no harness$/m);
  assert.match(failed.output, /\nFailed: test-layout$/);
  const moved = await ntsQuickCheck(tree, good, signal);
  assert.deepEqual(moved, { ok: false, output: `the tree's HEAD is ${bad}, not ${good}` });

  // Past its bound it is stopped, with what it started, and says so.
  await write("tooling/gate/test-layout.ts", "setInterval(() => {}, 1000);\n");
  const hung = await commit();
  const stopped = await ntsQuickCheck(tree, hung, signal, 3);
  assert.equal(stopped.ok, false);
  assert.match(stopped.output, /did not finish within 3 s/);
  // The host stopping is no verdict on the commit.
  await assert.rejects(ntsQuickCheck(tree, hung, AbortSignal.timeout(1_000)));
});

test("a change's paths are those since it left main, a moved file at both its places", async (t) => {
  const { tree, git, commit } = await standInTree(t);
  await commit();
  await git("checkout", "-q", "-b", "900");
  await mkdir(join(tree, "tooling/other"));
  await git("mv", "tooling/gate/test-layout.ts", "tooling/other/layout.ts");
  const moved = await commit();
  assert.deepEqual(await changedPaths(tree, moved), [
    "tooling/gate/test-layout.ts",
    "tooling/other/layout.ts",
  ]);
  // So moving a file out of a guarded folder still asks for reviewed's sign-off.
  const unread = {} as Capability<never>;
  const { signoff } = ntsTaskParts({ root: tree, landing: unread, fullCheck: unread });
  assert.deepEqual(await signoff!(tree, moved), ["tooling/gate/test-layout.ts"]);
});

const issue = {
  number: 900,
  title: "Make the thing durable",
  body: "**Goal:** durable.",
  labels: ["task", "area:runtime"],
} as Issue;
const card = { assignment: "a", issue, branch: "900", tree: "/tree", instructions: "" };

test("a sprint worker is told to build at once, which proofs are waived, and what is owed", () => {
  const brief = sprint.briefs!.worker!({ ...card, designStep: null });
  assert.match(brief, /then build the change at its cause/);
  assert.doesNotMatch(brief, /report_design|inner\.ts/);
  assert.match(brief, /docs\/contributing\/lessons\/: soundness\.md/);
  const [told] = sprintWorkerInstructions();
  assert.match(
    told!,
    /^Waived, .*inner\.ts, agree, hir-compare, the TypeScript records proof .*the five test262 records/m,
  );
  assert.match(told!, /The coordinator decides every exception/);
  assert.match(sprintReviewerInstructions()[0]!, /^Block only on harm: /m);
  // The coordinator may still ask one sprint task for a design.
  const asked = sprint.briefs!.worker!({ ...card, designStep: "approve" });
  assert.match(asked, /Do not edit code until the design is approved/);
});

test("a reviewed worker's next steps follow how its task takes a design", () => {
  assert.match(
    workerBrief({ ...card, designStep: "approve" }),
    /Do not edit code until the design is approved\.\nAfter approval: build it, prove it/,
  );
  assert.match(firstSteps("report", "build it."), /Do not wait for an answer/);
  assert.equal(firstSteps(null, "build it."), "Now: read what the card points at, then build it.");
});

test("what a sprint worker starts with fits what its harness reads, and names real files", async () => {
  const words = [
    ...sprintWorkerInstructions(),
    sprint.briefs!.worker!({ ...card, designStep: null }),
  ].join("\n");
  // Codex reads this much of a project's instructions (host/agent-environment.ts), and
  // drops the rest without a word; its own default is 32 KiB.
  const setting = agentEnvironment({}, { codexMcpServers: [], claudePlugins: [] })
    .codexServerArgs!.map((arg) => /^project_doc_max_bytes=(\d+)$/.exec(arg)?.[1])
    .find(Boolean);
  const agents = await readFile(join(ntsConfig.root, "AGENTS.md"));
  assert.ok(agents.byteLength + Buffer.byteLength(words) <= Number(setting));
  assert.ok(Buffer.byteLength(words) <= 8 * 1024, `${Buffer.byteLength(words)} bytes is not short`);
  const files = new Set(words.match(/\b(?:tooling|docs)\/[\w./-]+\.(?:ts|json|md)\b/g));
  assert.ok(files.size >= 5);
  for (const file of files) await access(join(ntsConfig.root, file));
});
