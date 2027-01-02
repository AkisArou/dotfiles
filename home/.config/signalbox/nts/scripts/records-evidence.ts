// Whether the TypeScript suite, and test262's language directory for a change to the compiler's
// core, were compared for the change in this tree, and lost nothing. The
// laptops run it (the coordinator's macbook-records.sh) and keep each job's folder; this reads them.
// Run by quick.sh in the task's tree. #1982 and #1940 each broke main because nothing asked.
//
//   node records-evidence.ts
//
// A run counts for every commit whose compiler change is the same patch, so a reworded or cleanly
// rebased commit keeps it. records-known.tsv beside the jobs is the coordinator's: a case main
// itself loses (its path), or a commit let through (12 or more hex digits), a tab, and why.
import { execFileSync } from "node:child_process";
import { existsSync, readdirSync, readFileSync } from "node:fs";
import { homedir } from "node:os";
import { join } from "node:path";

const cache = process.env.XDG_CACHE_HOME ?? join(homedir(), ".cache");
const coordinator = join(cache, "nts-scratch/coordinator");
const jobs = join(coordinator, "macbook-records");
const git = (args: string[], input?: string) =>
  execFileSync("git", ["--no-optional-locks", ...args], {
    encoding: "utf8",
    input,
    maxBuffer: 1 << 29,
    stdio: ["pipe", "pipe", "ignore"],
  }).trim();
const text = (path: string) => (existsSync(path) ? readFileSync(path, "utf8") : "");
const rows = (path: string) =>
  text(path)
    .split("\n")
    .filter((line) => line && !line.startsWith("#"))
    .map((line) => line.split("\t"));

/** What the suite's programs are compiled from: no page, no test of its own, no other platform. */
const SOURCES = [
  "compiler",
  "runtime",
  "Cargo.toml",
  "Cargo.lock",
  ":(exclude,glob)**/*.md",
  ":(exclude,glob)**/tests/**",
  ":(exclude)compiler/codegen/napi",
  ...["chromium", "gtk", "objc", "react", "sdk", "winrt"].map(
    (name) => `:(exclude)runtime/${name}`,
  ),
];
const head = git(["rev-parse", "HEAD"]);
const base = (commit: string) => git(["merge-base", "main", commit]);
const paths = git(["diff", "--name-only", base(head), head, "--", ...SOURCES])
  .split("\n")
  .filter(Boolean);
const only = (folder: RegExp) => paths.every((path) => folder.test(path));
const needed = !paths.length
  ? []
  : only(/^(compiler\/(codegen\/jvm|jvm-emitter)|runtime\/jvm)\//)
    ? ["jvm"]
    : only(/^(compiler\/codegen\/(c|llvm)|runtime\/c)\//)
      ? ["c", "llvm"]
      : ["c", "llvm", "jvm"];

const patch = (commit: string) =>
  git(["patch-id", "--stable"], git(["diff", base(commit), commit, "--", ...SOURCES]) + "\n").split(
    " ",
  )[0];
const known = rows(join(coordinator, "records-known.tsv")).map(([what]) => what!);
/** A commit let through, or one whose compiler change is the same patch: rebased, or its jar rebuilt. */
const waived = known.some((what) => {
  if (!/^[0-9a-f]{12,40}$/.test(what)) return false;
  if (head.startsWith(what)) return true;
  try {
    return patch(what) === patch(head);
  } catch {
    return false; // its commit is gone from this clone
  }
});

/** A job's folder, in the queue or ended, when it ran this very change. */
function* mine(): Generator<{ name: string; folder: string; waiting: boolean }> {
  const branch = git(["branch", "--show-current"]).split("-")[0];
  const own = patch(head);
  for (const [folder, waiting] of [
    [jobs, false],
    [join(jobs, "queue"), true],
  ] as const)
    for (const name of existsSync(folder) ? readdirSync(folder).sort() : []) {
      if (!/^\d{4}-.*-(typescript(-jvm)?|test262)(-again\d+)?$/.test(name)) continue;
      const fields = new Map(rows(join(folder, name, "job")).map(([key, value]) => [key, value]));
      const commit = fields.get("commit");
      if (!commit || (commit !== head && fields.get("branch")?.split("-")[0] !== branch)) continue;
      try {
        if (commit === head || patch(commit) === own)
          yield { name, folder: join(folder, name), waiting };
      } catch {
        // its commit is gone from this clone: it proves nothing here
      }
    }
}

/** What an ended comparison says: nothing when it is green, or lost only what main loses too. */
function verdict(folder: string, label: string): string | undefined {
  const ran = rows(join(folder, "results")).find(([name]) => name === label);
  if (!ran) return undefined;
  if (ran[1] === "0" && /^ +reconciled$/m.test(text(join(folder, "logs", `${label}.log`))))
    return "";
  const lost = text(join(folder, "logs", `${label}.lost.txt`))
    .split("\n")
    .filter(Boolean);
  if (!lost.length) return `${label} ended without a verdict: ${folder}`;
  const fresh = lost.filter(
    (line) => !known.some((what) => line.split("\t")[1]?.startsWith(`${what}:`)),
  );
  if (!fresh.length) return "";
  return [`${label} got worse in ${fresh.length} case(s), all in ${folder}/logs/${label}.lost.txt`]
    .concat(fresh.slice(0, 10).map((line) => `  ${line.slice(0, 260)}`))
    .join("\n");
}

if (needed.length && !waived) {
  const found = [...mine()];
  const labels = needed.map((backend) => `typescript-${backend}`);
  if (paths.some((path) => path.startsWith("compiler/core/"))) labels.unshift("language-c");
  const bad = labels.flatMap((label) => {
    const said = found.filter((job) => !job.waiting).map((job) => verdict(job.folder, label));
    const last = said.filter((why) => why !== undefined).at(-1); // the newest run decides
    if (last !== undefined) return last ? [last] : [];
    const queued = found.find(
      (job) => job.waiting && rows(join(job.folder, "commands")).some(([name]) => name === label),
    );
    return [
      queued
        ? `${label} is still in line or running: ${queued.name}`
        : `${label} was never run for this change`,
    ];
  });
  if (bad.length) {
    console.log(
      [
        ...bad,
        "A compiler or runtime change lands with these green on the backends it reaches. From your release build, in a unit you wait for:",
        `  ${coordinator}/macbook-records.sh <nts> <tree> typescript`,
        "A case that main loses too, or a loss you think is right: ask the coordinator.",
      ].join("\n"),
    );
    process.exitCode = 1;
  }
}
