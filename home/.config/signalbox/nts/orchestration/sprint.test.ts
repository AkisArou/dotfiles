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
import {
  coordinatorInstructions,
  firstSteps,
  reviewerBrief,
  workerBrief,
  workerResumeBrief,
} from "./briefs.ts";
import { ntsQuickCheck } from "./quick-check.ts";
import type { Ran, RunProgram } from "./line-job.ts";
import { sprint, sprintReviewerInstructions, sprintWorkerInstructions } from "./sprint.ts";
import { changedPaths, CORE_PATHS, ntsTaskParts } from "./task-parts.ts";

const run = promisify(execFile);
const TASK = {
  issue: 900,
  issues: [900],
  title: "Make the thing durable",
  labels: ["task", "area:runtime"],
};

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

test("a sprint change's fixes are first held to their commits' messages", async (t) => {
  const { tree, git, commit, write } = await standInTree(t);
  await commit();
  await write("a.txt", "a");
  await git("add", "-A");
  await git("commit", "-q", "-m", "one\n\nPart of #900");
  const sha = await git("rev-parse", "HEAD");
  const [first] = sprint.steps;
  assert.equal(first?.name, "named-fixes");
  if (first?.kind !== "check") return assert.fail("a check");
  const step = (...parts: boolean[]) =>
    ({
      change: changeOf(
        TASK,
        sha,
        [],
        parts.map((part) => ({ issue: 900, commit: sha, part })),
      ),
      tree,
      signal: new AbortController().signal,
    }) as unknown as StepContext;
  assert.equal(await first.when!(step()), false, "a report that names no fixes has none to hold");
  assert.equal(await first.when!(step(true)), true);
  assert.equal((await first.run(step(true))).ok, true);
  const refused = await first.run(step(false));
  assert.equal(refused.ok, false);
  assert.match(refused.output, /its message has no "Fixes #900"/);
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

/**
 * A stand-in for the machine: systemctl's calls are recorded, and systemd-run and admit.ts
 * give way to `during`, handed the command admit.ts would run and a way to run it here.
 */
function standInMachine(
  during: (command: string[], here: () => Promise<Ran>, signal: AbortSignal) => Promise<Ran>,
) {
  const calls: string[][] = [];
  const program: RunProgram = async (file, args, { cwd, signal }) => {
    calls.push([file, ...args]);
    if (file === "systemctl") return { code: 5, stdout: "", stderr: "not loaded" };
    const here = ([program, ...rest]: readonly string[]) =>
      new Promise<Ran>((resolve) => {
        const env = { ...process.env, PATH: `${dirname(process.execPath)}:${process.env.PATH}` };
        execFile(program!, rest, { cwd, env }, (error, stdout, stderr) =>
          resolve({ code: error ? Number(error.code) : 0, stdout, stderr }),
        );
      });
    // The tree's state is asked of git itself, outside the line.
    if (file === "timeout") return here([file, ...args]);
    assert.equal(file, "systemd-run");
    const command = args.slice(args.lastIndexOf("--") + 1);
    return during(command, () => here(command), signal!);
  };
  return { calls, program, stops: () => calls.filter(([file]) => file === "systemctl") };
}
const STOP = ["systemctl", "--user", "stop"];
const UNIT = "nts-quick-900.service";
const VERDICT = (code: number, kills = 0) => `\nquick-check: exit ${code}, oom kills ${kills}\n`;
const ran = (code: number | null, stdout = "", stderr = ""): Ran => ({ code, stdout, stderr });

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
  // The script itself runs, with admit.ts's lines beside its output.
  const { program, calls } = standInMachine(async (_command, here) => {
    const result = await here();
    return { ...result, stderr: `memory: 900 quick check starts\n${result.stderr}` };
  });
  const check = (sha: string, seconds?: number) =>
    ntsQuickCheck({ issue: 900, tree, commit: sha }, signal, {
      run: program,
      ...(seconds ? { seconds } : {}),
    });
  const good = await commit();
  const passed = await check(good);
  assert.equal(passed.ok, true, passed.output);
  // And the laptops' TypeScript result, which this change owes none of.
  assert.equal(passed.output.match(/^PASS /gm)?.length, CHECKS.length + 1);
  assert.doesNotMatch(passed.output, /quick-check: |memory: /);

  await write(
    "tooling/gate/test-layout.ts",
    "console.error('tests/new.rs joins no harness'); process.exit(1);\n",
  );
  const waited = () => calls.filter(([file]) => file === "systemd-run").length;
  const before = waited();
  const loose = await check(good);
  assert.deepEqual(loose, { ok: false, output: "uncommitted changes: commit first" });
  assert.equal(waited(), before, "what git answers at once waits in no line");
  const bad = await commit();
  const failed = await check(bad);
  assert.equal(failed.ok, false);
  assert.match(failed.output, /^FAIL test-layout\ntests\/new\.rs joins no harness$/m);
  assert.match(failed.output, /\nFailed: test-layout$/);
  const moved = await check(good);
  assert.deepEqual(moved, { ok: false, output: `the tree's HEAD is ${bad}, not ${good}` });
  assert.equal(waited(), before + 1, "nor does a commit the tree is not at");

  // Past its bound it is stopped, with what it started, and says so.
  await write("tooling/gate/test-layout.ts", "setInterval(() => {}, 1000);\n");
  const hung = await commit();
  const stopped = await check(hung, 3);
  assert.equal(stopped.ok, false);
  assert.match(stopped.output, /did not finish within 3 s/);
});

/** One check in a tree that is only a name: `during` plays the machine. */
async function checked(t: Parameters<typeof standInTree>[0], result: Ran) {
  const { tree, commit } = await standInTree(t);
  const sha = await commit();
  const machine = standInMachine(async () => result);
  const { signal } = new AbortController();
  return {
    ...machine,
    outcome: ntsQuickCheck({ issue: 900, tree, commit: sha }, signal, { run: machine.program }),
  };
}

test("the quick check is a job of the machine's line, in its issue's unit", async (t) => {
  const { outcome, calls } = await checked(t, ran(0, `quick-check: start\nPASS a\n${VERDICT(0)}`));
  assert.deepEqual(await outcome, { ok: true, output: "PASS a" });
  // What a host before this one left running goes first: its name must be free.
  assert.deepEqual(calls[1], [...STOP, UNIT]);
  assert.equal(calls.length, 3, "a check that ended leaves nothing to stop");
  const launched = calls[2]!;
  for (const option of ["--user", "--wait", "--pipe", "--collect", `--unit=${UNIT}`])
    assert.ok(launched.includes(option), option);
  const admit = launched.indexOf("tooling/gate/admit.ts");
  assert.deepEqual(launched.slice(admit + 1, admit + 8), [
    ...["--key", "quick-check", "--priority", "agent"],
    ...["--what", "900 quick check", "--"],
  ]);
});

test("an evicted quick check counts only the run in its place", async (t) => {
  const first = "quick-check: start\nFAIL cut short\n";
  const evicted = (code: number, line: string) =>
    checked(t, ran(code, `${first}quick-check: start\n${line}\n${VERDICT(code)}`, "was evicted"));
  assert.deepEqual(await (await evicted(0, "PASS a")).outcome, { ok: true, output: "PASS a" });
  assert.deepEqual(await (await evicted(1, "FAIL a")).outcome, { ok: false, output: "FAIL a" });
});

test("a quick check that could not run is a fault, never the worker's failure", async (t) => {
  const faults: [Ran, RegExp][] = [
    // admit.ts's own refusal and crash, the latter with the script's own failing status.
    [ran(125, "", "admit: cannot start the command's slice"), /exit 125\): admit: cannot start/],
    [ran(1, "", "Error: Cannot find module"), /exit 1\): Error: Cannot find module/],
    // Evicted, and not run again; its unit stopped by another hand.
    [ran(137, "quick-check: start\nPASS a\n", "was evicted; not run again"), /not run again/],
    [ran(null, "quick-check: start\n"), /\(stopped\): it said nothing/],
    // The machine out of memory took a check, so the script counts it as failed.
    [
      ran(1, `quick-check: start\nFAIL a\n${VERDICT(1, 1)}`, "killed again"),
      /ran out of memory .*killed again/,
    ],
    [ran(3, `quick-check: start\nno scratch\n${VERDICT(3)}`), /exited 3: no scratch/],
  ];
  for (const [result, message] of faults) {
    const { outcome, stops } = await checked(t, result);
    await assert.rejects(outcome, message);
    // Whatever is left of a check without a verdict is stopped.
    const ended = /quick-check: exit/.test(result.stdout);
    assert.deepEqual(stops().slice(1), ended ? [] : [[...STOP, "--no-block", UNIT]]);
  }
});

test("a cancelled quick check stops its unit, and the next one runs from the start", async (t) => {
  const { tree, commit } = await standInTree(t);
  const host = new AbortController();
  let runs = 0;
  // The first runs until its host stops or the task is cancelled; the second is the next host's.
  const { program, calls } = standInMachine((_command, _here, signal) =>
    ++runs === 1
      ? new Promise((resolve) => {
          signal.addEventListener("abort", () => resolve(ran(null, "quick-check: start\n")));
          setImmediate(() => host.abort(new Error("the host stops")));
        })
      : Promise.resolve(ran(0, `quick-check: start\nPASS a\n${VERDICT(0)}`)),
  );
  const task = { issue: 900, tree, commit: await commit() };
  await assert.rejects(ntsQuickCheck(task, host.signal, { run: program }), /the host stops/);
  assert.deepEqual(calls.at(-1), [...STOP, "--no-block", UNIT]);
  const again = await ntsQuickCheck(task, new AbortController().signal, { run: program });
  assert.equal(again.ok, true);
  assert.equal(runs, 2);
  assert.deepEqual(calls.at(-2), [...STOP, UNIT], "a unit still there is stopped first");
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

test("a compiler change passes only with the TypeScript suite's own verdict on it", async (t) => {
  const { directory, tree, write, git, commit } = await standInTree(t);
  await commit();
  await git("checkout", "-q", "-b", "900");
  await write("compiler/core/src/lib.rs", "fn one() {}\n");
  const sha = await commit();
  const coordinator = join(directory, ".cache/nts-scratch/coordinator");
  const script = join(import.meta.dirname, "../scripts/records-evidence.ts");
  const look = () =>
    new Promise<Ran>((resolve) => {
      const env = { ...process.env, XDG_CACHE_HOME: join(directory, ".cache") };
      execFile(process.execPath, [script], { cwd: tree, env }, (error, stdout, stderr) =>
        resolve({ code: error ? Number(error.code) : 0, stdout, stderr }),
      );
    });
  const job = async (name: string, files: Record<string, string>) => {
    for (const [file, content] of Object.entries(files)) {
      const path = join(coordinator, "macbook-records", name, file);
      await mkdir(dirname(path), { recursive: true });
      await writeFile(path, content);
    }
  };
  const identity = `branch\t900\ncommit\t${sha}\nsuite\ttypescript\n`;
  const green = (label: string) => ({ [`logs/${label}.log`]: "  reconciled\n" });

  assert.match(
    (await look()).stdout,
    /language-c was never run[^]*typescript-c was never run for this change/,
  );
  await job("0102-000000-a-typescript", {
    job: identity,
    results: "language-c\t0\t300\ntypescript-c\t0\t900\ntypescript-llvm\t0\t900\n",
    ...green("language-c"),
    ...green("typescript-c"),
    ...green("typescript-llvm"),
  });
  const commands = "typescript-jvm\tnode x\n";
  await job("queue/0102-000000-a-typescript-jvm", { job: identity, commands });
  const half = await look();
  assert.equal(half.code, 1);
  assert.match(half.stdout, /^typescript-jvm is still in line or running/);
  // A wrong answer is named; one the coordinator says main has too is not this change's.
  await job("0102-000000-a-typescript-jvm", {
    job: identity,
    results: "typescript-jvm\t1\t600\n",
    "logs/typescript-jvm.log": "  1  REGRESSED\n",
    "logs/typescript-jvm.lost.txt": "REGRESSED\ttests/typescript/a.ts: pass -> wrong\n",
  });
  assert.match((await look()).stdout, /got worse in 1 case[^]*tests\/typescript\/a\.ts/);
  await writeFile(join(coordinator, "records-known.tsv"), "tests/typescript/a.ts\tmain too\n");
  assert.equal((await look()).code, 0);
  // A reworded commit keeps its run; another change to the compiler owes its own.
  await git("commit", "-q", "--amend", "-m", "said better");
  assert.equal((await look()).code, 0);
  await write("compiler/core/src/lib.rs", "fn two() {}\n");
  await commit();
  assert.match((await look()).stdout, /typescript-c was never run/);
});

test("a sprint worker is told to build at once, which proofs are waived, and what is owed", () => {
  const brief = sprint.briefs!.worker!({ ...card, designStep: null });
  assert.match(brief, /then build the change at its cause/);
  assert.doesNotMatch(brief, /report_design|inner\.ts/);
  assert.match(brief, /docs\/contributing\/lessons\/: soundness\.md/);
  const [told] = sprintWorkerInstructions();
  assert.match(told!, /^Waived, .*inner\.ts, agree, hir-compare, the five test262 records/m);
  assert.match(told!, /The coordinator decides every exception/);
  assert.match(sprintReviewerInstructions()[0]!, /^Block only on harm: /m);
  // The coordinator may still ask one sprint task for a design.
  const asked = sprint.briefs!.worker!({ ...card, designStep: "approve" });
  assert.match(asked, /Do not edit code until the design is approved/);
});

const beside = {
  number: 901,
  title: "Name the thing",
  body: "**Goal:** a name.",
  labels: ["task", "area:tooling"],
} as Issue;

test("a worker with several issues gets every card and the rules for them, one issue neither", () => {
  const resume = {
    ...card,
    fresh: false,
    phase: "build",
    designStep: null,
    design: "",
    commit: null,
    note: "",
  };
  for (const [one, several] of [
    [
      workerBrief({ ...card, designStep: null }),
      workerBrief({ ...card, with: [beside], designStep: null }),
    ],
    [
      sprint.briefs!.worker!({ ...card, designStep: null }),
      sprint.briefs!.worker!({ ...card, with: [beside], designStep: null }),
    ],
    [workerResumeBrief(resume), workerResumeBrief({ ...resume, with: [beside] })],
    [
      sprint.briefs!.workerResume!(resume),
      sprint.briefs!.workerResume!({ ...resume, with: [beside] }),
    ],
  ] as const) {
    assert.doesNotMatch(one, /several|2 issues|dropped|Part of/);
    assert.match(several, /This task has 2 issues, and #900 leads\./);
    assert.match(several, /## #900, Make the thing durable\n\n\*\*Goal:\*\* durable\./);
    assert.match(several, /## #901, Name the thing\n\n\*\*Goal:\*\* a name\./);
    assert.match(several, /its proof is red, the lead included, take its commit out/);
    assert.match(several, /One build and one proof, at the tip/);
    assert.match(several, /Never hold a finished fix for an unfinished one/);
    // Its reading covers the other card's area too.
    assert.match(several, /concurrency\.md/);
    assert.doesNotMatch(one, /concurrency\.md/);
  }
});

test("a reviewer reads each commit of several issues against its own card", () => {
  const review = {
    assignment: "a",
    issue: 900,
    title: issue.title,
    commit: "a".repeat(40),
    tree: "/tree",
    design: "",
    summary: "green",
    previous: [],
    labels: issue.labels,
  };
  for (const brief of [reviewerBrief, sprint.briefs!.reviewer!]) {
    assert.doesNotMatch(brief(review), /against its own issue/);
    const several = brief({ ...review, with: [beside] });
    assert.match(
      several,
      /The change fixes #901 too, .*Read each commit against its own issue's card/,
    );
    assert.match(several, /## #901, Name the thing\n\n\*\*Goal:\*\* a name\./);
  }
});

test("the coordinator is told when to merge issues, and that a submitted task holds no slot", () => {
  const [told] = coordinatorInstructions();
  assert.match(told!, /assign_task's with .* add_issue .*Merge two to four small fixes/);
  assert.match(told!, /Never merge a representation change, .* a revert, an essential fix/);
  assert.match(told!, /A submitted task .* holds none; settings\.json submittedTasks bounds those/);
  assert.doesNotMatch(told!, /one fresh worker per issue|how many tasks run at once/);
});

// Why the landing is told the lead: what it does with the issue it takes the change for.
test("the landing closes the lead on the last commit only when no commit names it", async (t) => {
  const { namingIssue } = (await import(join(ntsConfig.root, "tooling/landing/git.ts"))) as {
    namingIssue(git: { root: string }, base: string, tip: string, issue: number): string;
  };
  const { tree, git, commit, write } = await standInTree(t);
  await git("config", "user.name", "T");
  await git("config", "user.email", "t@example.invalid");
  const base = await commit();
  const change = async (...messages: string[]) => {
    await git("reset", "-q", "--hard", base);
    for (const [index, message] of messages.entries()) {
      await write(`${index}.txt`, message);
      await git("add", "-A");
      await git("commit", "-q", "-m", message);
    }
    const tip = await git("rev-parse", "HEAD");
    return { tip, landed: namingIssue({ root: tree }, base, tip, 900) };
  };
  // Named by its own commit, finished or not, whichever commit is last: landed as it is.
  for (const lead of ["Fixes #900", "Part of #900"]) {
    const { tip, landed } = await change(`lead\n\n${lead}`, "other\n\nFixes #901");
    assert.equal(landed, tip, lead);
  }
  // Named by none: the last commit, another issue's, closes the lead.
  const { landed } = await change("lead", "other\n\nFixes #901");
  assert.match(
    await git("log", "-1", "--format=%B", landed),
    /^other\n\nFixes #901\n\nFixes #900$/,
  );
  // An issue beside the lead that no commit names gets nothing: it would stay open.
  const unnamed = await change("lead\n\nFixes #900", "other");
  assert.equal(unnamed.landed, unnamed.tip);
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
