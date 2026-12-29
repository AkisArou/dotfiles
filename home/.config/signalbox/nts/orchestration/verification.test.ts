// What takes a landed change back off main (task-parts.ts, revertedOnMain): a commit on
// main after it that reverts one of its commits and is not reverted back in turn.
import { test } from "node:test";
import assert from "node:assert/strict";
import { execFile } from "node:child_process";
import { mkdtemp, rm, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { promisify } from "node:util";
import { revertedOnMain } from "./task-parts.ts";

const run = promisify(execFile);

test("a landing is undone by a standing revert of one of its commits on main", async (t) => {
  const root = await mkdtemp(join(tmpdir(), "nts-reverted-"));
  t.after(() => rm(root, { recursive: true, force: true }));
  const git = async (...args: string[]) =>
    (
      await run("git", ["-c", "user.name=T", "-c", "user.email=t@example.invalid", ...args], {
        cwd: root,
      })
    ).stdout.trim();
  const commit = async (name: string, message = name) => {
    await writeFile(join(root, name), name);
    await git("add", name);
    await git("commit", "-q", "-m", message);
    return git("rev-parse", "HEAD");
  };
  await git("init", "-q", "-b", "main");
  const base = await commit("base");
  const first = await commit("first", "first\n\nFixes #7");
  const tip = await commit("second");
  const landed = { base, tip };
  const other = await commit("other");
  assert.equal(await revertedOnMain(root, landed, other), undefined, "nothing reverts it");
  await git("revert", "--no-edit", other);
  assert.equal(
    await revertedOnMain(root, landed, await git("rev-parse", "HEAD")),
    undefined,
    "a revert of another landing's commit is not this one's",
  );

  // The full check reverts the landing's first commit, its culprit.
  await git("revert", "--no-edit", first);
  const revert = await git("rev-parse", "HEAD");
  const { undone, issues } = (await revertedOnMain(root, landed, revert))!;
  assert.deepEqual(issues, [7], "the issue the reverted commit names is built again");
  assert.ok(
    undone.startsWith(
      `${revert.slice(0, 12)} on main reverts ${first.slice(0, 12)}, from this task's landing (${base.slice(0, 12)}..${tip.slice(0, 12)}). Its message:\nRevert "first"\n\nThis reverts commit ${first}.`,
    ),
    undone,
  );
  assert.ok(undone.endsWith(`git revert --no-edit ${revert.slice(0, 12)}.`), undone);
  // A landing named by its tip alone is that commit alone: the revert is of another.
  assert.equal(await revertedOnMain(root, { base: null, tip }, revert), undefined);

  // Reverted back, the change is on main again.
  await git("revert", "--no-edit", revert);
  assert.equal(await revertedOnMain(root, landed, await git("rev-parse", "HEAD")), undefined);
});
