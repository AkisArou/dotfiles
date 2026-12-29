// What nts gives the kit's stacks: a pool tree of the stack's own, its members submitted in
// order, a landed member's tree given back, and one set of laptop records of its tip.
import { test } from "node:test";
import assert from "node:assert/strict";
import { execFile } from "node:child_process";
import { mkdir, mkdtemp, readFile, rm, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { promisify } from "node:util";
import type { Capability } from "signalbox/core";
import type { StackContext } from "@signalbox/kit/orchestration/workflow";
import type { Ran, RunProgram } from "./line-job.ts";
import { sprint, stacked } from "./sprint.ts";
import { endStackChecks, stackRecords } from "./stack-records.ts";
import { ntsTaskParts, release, releaseStackTree, stackTree } from "./task-parts.ts";

const ID = "0f6c1b1e-8f0e-4c43-9a55-3f1f0f0a1b2c";
const { signal } = new AbortController();

// pool.ts on one repository: a tree a branch, `give` with the real one's rules.
const POOL = `import { execFileSync } from "node:child_process";
import { appendFileSync, existsSync, rmSync } from "node:fs";
import { join } from "node:path";
const [command, branch, option] = process.argv.slice(2);
const root = process.cwd(), git = (...args) => execFileSync("git", args, { encoding: "utf8" });
const trees = () => git("worktree", "list", "--porcelain").split("\\n\\n")
  .filter((block) => block.includes("branch refs/heads/") && !block.includes("refs/heads/main"))
  .map((block) => ({ name: "t", path: block.match(/^worktree (.*)$/m)[1], state: "held",
    task: block.match(/branch refs\\/heads\\/(.*)$/m)[1] }));
if (command !== "status") appendFileSync(join(root, "../pool.log"), process.argv.slice(2).join(" ") + "\\n");
// The machine is busy once: ask again.
if (existsSync(join(root, "../busy"))) { rmSync(join(root, "../busy")); process.exit(75); }
const mine = trees().find((tree) => tree.task === branch);
if (command === "status") console.log(JSON.stringify({ version: 3, pool: root, trees: trees() }));
else if (command === "take") { if (!mine) git("worktree", "add", "-q", "-b", branch, join(root, "../" + branch), "main"); }
else if (command === "give") {
  if (!mine) { console.error("no pool tree is " + branch); process.exit(1); }
  if (existsSync(join(root, "../used"))) { console.error("pid 7 zsh still uses it"); process.exit(1); }
  git("worktree", "remove", "--force", mine.path);
  if (option === "--discard") git("branch", "-q", "-D", branch);
}
`;

async function pool(t: { after(work: () => Promise<void>): void }) {
  const directory = await mkdtemp(join(tmpdir(), "nts-stack-"));
  t.after(() => rm(directory, { recursive: true, force: true }));
  const root = join(directory, "repo");
  await mkdir(join(root, "tooling/landing"), { recursive: true });
  await writeFile(join(root, "tooling/landing/pool.ts"), POOL);
  await writeFile(
    join(root, "tooling/landing/check.ts"),
    `import { appendFileSync } from "node:fs";
appendFileSync(process.argv[1].replace("repo/tooling/landing/check.ts", "check.log"), JSON.stringify([process.cwd(), ...process.argv.slice(2)]) + "\\n");\n`,
  );
  const git = async (cwd: string, ...args: string[]) =>
    (
      await promisify(execFile)(
        "git",
        ["-c", "user.name=T", "-c", "user.email=t@example.invalid", ...args],
        { cwd },
      )
    ).stdout.trim();
  await git(root, "init", "-q", "-b", "main");
  await git(root, "add", "-A");
  await git(root, "commit", "-q", "-m", "initial");
  const commit = async (tree: string, path: string) => {
    await writeFile(join(tree, path), path);
    await git(tree, "add", "-A");
    await git(tree, "commit", "-q", "-m", path);
    return git(tree, "rev-parse", "HEAD");
  };
  const branches = async () =>
    (await git(root, "branch", "--format=%(refname:short)")).split("\n").sort();
  const log = async (name: string) =>
    (await readFile(join(directory, name), "utf8")).trim().split("\n");
  return { directory, root, git, commit, branches, log };
}

test("a stack owns one pool tree under its own name, and gives back no member's branch", async (t) => {
  const { directory, root, git, commit, branches, log } = await pool(t);
  await writeFile(join(directory, "busy"), "");
  const tree = await stackTree(root, ID, signal, 1);
  assert.deepEqual(tree, { path: join(directory, `stack-${ID}`), branch: `stack-${ID}` });
  assert.deepEqual(await stackTree(root, ID, signal, 1), tree, "the same after a restart");
  // A member's worker has its branch in a tree of its own; the stack replays its commit.
  await git(root, "worktree", "add", "-q", "-b", "900", join(directory, "900"), "main");
  const own = await commit(join(directory, "900"), "a.txt");
  await git(tree.path, "cherry-pick", own);

  await writeFile(join(directory, "used"), "");
  await assert.rejects(releaseStackTree(root, ID, signal, 1), /pid 7 zsh still uses it/);
  assert.ok((await branches()).includes(tree.branch), "a tree in use is kept, named");
  await rm(join(directory, "used"));
  await releaseStackTree(root, ID, signal, 1);
  assert.deepEqual(await branches(), ["900", "main"]);
  assert.equal(await git(root, "rev-parse", "900"), own);
  const asked = (await log("pool.log")).length;
  await releaseStackTree(root, ID, signal, 1);
  assert.equal((await log("pool.log")).length, asked, "releasing it again asks the pool nothing");
});

test("a landed member's tree goes back, its branch only when main has all of it", async (t) => {
  const { directory, root, git, commit, branches, log } = await pool(t);
  const member = async (branch: string) => {
    const path = join(directory, branch);
    await git(root, "worktree", "add", "-q", "-b", branch, path, "main");
    return { path, branch, commit: await commit(path, `${branch}.txt`) };
  };
  const [landed, more, dirty] = [await member("900"), await member("901"), await member("902")];
  // Main has their replays, which are other commits, after one of its own.
  await commit(root, "main.txt");
  for (const each of [landed, more, dirty]) await git(root, "cherry-pick", each.commit);
  await commit(more.path, "later.txt");
  await writeFile(join(dirty.path, "left.txt"), "");
  for (const each of [landed, more, dirty]) await release(root, each, signal, 1);
  assert.deepEqual(await branches(), ["901", "902", "main"]);
  assert.deepEqual(await log("pool.log"), ["give 900 --discard", "give 901", "detach 902"]);
  await release(root, landed, signal, 1);
  assert.equal((await log("pool.log")).length, 3, "one the landing reset is no longer ours");
});

test("a stack's members are submitted from the checkout, each after the one before it", async (t) => {
  const { directory, root, log } = await pool(t);
  const unread = {} as Capability<never>;
  const { landing } = ntsTaskParts({ root, landing: unread, fullCheck: unread });
  const submit = (commit: string, lead: number, after?: { lead: number; commit: string } | null) =>
    landing.submit(directory, commit, signal, {
      alone: false,
      lead,
      fixes: [],
      ...(after === undefined ? {} : { stack: { id: ID, attempt: 1, position: 0, after } }),
    });
  await submit("aaa", 900, null);
  await submit("bbb", 901, { lead: 900, commit: "aaa" });
  await submit("ccc", 902);
  assert.deepEqual(
    (await log("check.log")).map((line) => JSON.parse(line) as string[]),
    [
      [root, "aaa", "--no-wait", "--issue", "900"],
      [root, "bbb", "--no-wait", "--issue", "901", "--after", "aaa"],
      [directory, "ccc", "--no-wait", "--issue", "902"],
    ],
  );
});

type Step = { name: string; verdict: string; why?: string; lost?: string };
/** The laptops' script and the machine's line, answering from `sets`: each suite's state as it changes. */
function laptops(
  states: Record<string, string[]>,
  steps: Record<string, Step[]> = {},
  build: { code: number; output: string } = { code: 0, output: "" },
) {
  const calls: string[][] = [];
  const ran = (stdout: unknown, code = 0, stderr = ""): Ran => ({
    code,
    stdout: typeof stdout === "string" ? stdout : JSON.stringify(stdout),
    stderr,
  });
  const run: RunProgram = async (file, args) => {
    if (file === "systemctl") return ran("");
    if (file === "systemd-run") {
      calls.push(["build", ...args.slice(-3)]);
      return ran(
        `\nstack-build: start\n${build.output}\n\nstack-build: exit ${build.code}, oom kills 0\n`,
      );
    }
    const [verb, ...rest] = args,
      suite = rest[rest.indexOf("--suite") + 1]!;
    const left = states[suite]!;
    if (verb === "status") {
      const state = left.length > 1 ? left.shift()! : left[0]!;
      if (state === "away") return ran("", 255, "ssh: no route to host");
      return ran({ suite, state, jobs: [] });
    }
    calls.push([verb!, suite, ...rest.slice(rest.indexOf("--suite") + 2)]);
    if (verb === "submit") return ran({ suite, state: "waiting", jobs: [] });
    const counts = (lost: boolean) => ({ changed: 0, regressed: lost ? 12 : 0, missing: 0 });
    const measured = (steps[suite] ?? [{ name: `${suite}-c`, verdict: "passed" }]).map((step) => ({
      // One that never ran has no counts and no log.
      ...(step.why ? {} : { ...counts(step.verdict === "lost"), log: `/logs/${suite}/c.log` }),
      ...step,
    }));
    return ran({
      ok: measured.every((step) => step.verdict === "passed"),
      steps: measured,
    });
  };
  const check = stackRecords({ script: "/laptops", run, pauseMs: 1 });
  return {
    calls,
    run,
    check: (paths = ["compiler/codegen/llvm/a.rs", "compiler/codegen/c/b.rs", "runtime/c/c.h"]) =>
      check(context(paths)),
  };
}
const TIP = "b".repeat(40);
const context = (paths: string[]) =>
  ({
    id: ID,
    attempt: 2,
    tip: TIP,
    tree: process.cwd(),
    signal,
    changes: [
      { issue: 900, commit: "a".repeat(40), paths },
      { issue: 901, commit: TIP, paths: ["docs/a.md"] },
    ],
  }) as unknown as StackContext;

test("the stacked workflow is the sprint, landing in stacks", () => {
  assert.equal(stacked.steps, sprint.steps);
  assert.deepEqual([stacked.stack.name, stacked.stack.place], ["records", "leave"]);
  assert.equal(sprint.stack, undefined);
});

test("a stack's records are submitted once, for its tip, and waited for", async () => {
  const states = ["absent", "waiting", "running", "done"];
  const first = laptops({ test262: [...states], typescript: [...states] });
  const passed = await first.check();
  assert.equal(passed.ok, true, passed.output);
  assert.match(passed.output, /; logs \/logs\/test262 \/logs\/typescript$/);
  const submitted = ["--kind", "stack", "--tree", process.cwd(), "--binary"];
  submitted.push(join(process.cwd(), "target/release/nts"));
  assert.deepEqual(first.calls, [
    ["build", "cargo", "build", "--release"],
    ["submit", "test262", ...submitted],
    ["submit", "typescript", ...submitted],
    ["result", "test262"],
    ["result", "typescript"],
  ]);
  // The host restarted meanwhile. The same sets are submitted again, without a build: a
  // submission cut off halfway leaves a set that is done and lacks jobs.
  const again = laptops({ test262: ["running", "done"], typescript: ["done"] });
  assert.equal((await again.check()).ok, true);
  assert.deepEqual(
    again.calls.map(([verb]) => verb),
    ["submit", "submit", "result", "result"],
  );
  // The JVM is measured beside C and LLVM unless only those two's own code changes.
  for (const path of ["compiler/core/a.rs", "tests/typescript/a/b.ts", "Cargo.lock", "new/c.rs"]) {
    const jvm = laptops({ test262: ["done"], typescript: ["absent", "done"] });
    await jvm.check(["runtime/c/nts_runtime.h", path]);
    assert.deepEqual(
      jvm.calls[2]!.slice(-6),
      ["--backend", "c", "--backend", "llvm", "--backend", "jvm"],
      path,
    );
  }
  const none = laptops({});
  assert.equal((await none.check(["docs/b.md", "tooling/landing/queue.ts"])).ok, true);
  assert.deepEqual(none.calls, []);
});

test("a laptop that is away or steps nobody measured are no verdict, and are asked for again", async () => {
  const asleep = laptops(
    { test262: ["done"], typescript: ["running", "unfinished"] },
    { typescript: [{ name: "typescript-llvm", verdict: "evicted", why: "the MacBook is asleep" }] },
  );
  assert.deepEqual(await asleep.check(), {
    ok: false,
    unfinished: true,
    output: "No verdict on typescript-llvm (evicted: the MacBook is asleep)",
  });
  // The kit runs the check again: the sets are submitted with the compiler they have.
  const again = laptops({ test262: ["done"], typescript: ["unfinished", "running", "done"] });
  assert.equal((await again.check()).ok, true);
  assert.deepEqual(
    again.calls.map(([verb]) => verb),
    ["submit", "submit", "result", "result"],
  );
  // A throw is unfinished to the kit too.
  const away = laptops({ test262: ["away"], typescript: ["done"] });
  await assert.rejects(away.check(), /status of test262 failed \(exit 255\): ssh: no route/);
});

test("a lost case is a red that blames nobody, and a tip that does not build is one too", async (t) => {
  const directory = await mkdtemp(join(tmpdir(), "nts-stack-"));
  t.after(() => rm(directory, { recursive: true, force: true }));
  const lost = join(directory, "c.lost.txt");
  await writeFile(
    lost,
    Array.from({ length: 12 }, (_, n) => `REGRESSED\ttests/${n}.ts: pass -> refused\n`).join(""),
  );
  const red = await laptops(
    { test262: ["unfinished", "unfinished"], typescript: ["done"] },
    {
      test262: [{ name: "language-c", verdict: "not-measured", why: "dropped" }],
      typescript: [{ name: "typescript-c", verdict: "lost", lost }],
    },
  ).check();
  assert.equal(red.ok, false);
  assert.equal(red.unfinished, undefined, "a lost case is lost, whatever is still unmeasured");
  assert.equal(red.culprits, undefined);
  assert.match(red.output, /^typescript-c: 12 regressed, 0 changed, 0 missing; every case: /m);
  assert.equal(red.output.match(/REGRESSED/g)?.length, 10);
  assert.match(red.output, /^Without a verdict: language-c \(not-measured: dropped\)$/m);
  assert.match(red.output, /in order: #900 at a{12}, #901 at b{12}\. None is blamed/);

  const broken = laptops(
    { test262: ["absent"], typescript: ["absent"] },
    {},
    {
      code: 101,
      output: "error[E0308]: mismatched types",
    },
  );
  const result = await broken.check();
  assert.equal(result.ok, false);
  assert.match(result.output, /does not build:\nerror\[E0308\]/);
  assert.equal(broken.calls.length, 1, "nothing is submitted");
});

test("a stack that ends stops its build and drops its sets, whatever the laptops say", async () => {
  const calls: string[][] = [];
  const run: RunProgram = async (file, args) => {
    calls.push([file, ...args]);
    if (file === "/laptops") throw new Error("ENOENT");
    return { code: 5, stdout: "", stderr: "not loaded" };
  };
  await endStackChecks(ID, process.cwd(), { script: "/laptops", run });
  assert.deepEqual(calls, [
    ["systemctl", "--user", "stop", `nts-stack-${ID}.service`],
    ["/laptops", "drop", "--stack", ID, "--why", "the stack ended"],
  ]);
});
