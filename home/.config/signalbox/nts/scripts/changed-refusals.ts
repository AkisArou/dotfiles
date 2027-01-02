// The landing's example-refusals step for the programs this change adds or edits: a program that
// refuses more of its functions than tooling/gate/example-refusals lists compares less with node
// than it says. Run by quick.sh in the task's tree, with the tree's build of the commit under check:
// an older build judged a program by what the compiler no longer does.
//
//   node changed-refusals.ts <tests/programs/name>...
import { execFileSync } from "node:child_process";
import { existsSync } from "node:fs";
import { basename, join } from "node:path";
import { pathToFileURL } from "node:url";

const changed = process.argv.slice(2);
const module = (path: string) => import(pathToFileURL(join(process.cwd(), path)).href);

/** The tree's build whose sources are HEAD's, by the digest each binary carries. */
async function buildOfHead(): Promise<string | undefined> {
  const builds = ["target/release/nts", "target/nts-dev/nts"].filter((path) => existsSync(path));
  if (!builds.length) return undefined;
  const { sourceDigest } = await module("tooling/bench/source-identity.ts");
  const wanted = `source digest ${sourceDigest(process.cwd(), "HEAD", "nts")}`;
  const built = (path: string) =>
    execFileSync(`./${path}`, ["version"], { encoding: "utf8" }).split("\n").includes(wanted);
  return builds.find(built);
}

// These two refuse on purpose; the landing's step leaves them out as well.
const programs = changed.filter(
  (program) => !["invalid", "unsupported"].includes(basename(program)),
);
const compiler = await buildOfHead();
if (!compiler) {
  console.log(
    `NOT CHECKED example-refusals: no build of this commit here to run ${programs.length} changed program(s); the landing looks`,
  );
  process.exit(0);
}
const gate = await module("tooling/gate/example-refusals.ts");
const limits: Map<string, number> = gate.readExampleRefusals();
const lines = await Promise.all(
  programs.map(async (program) => {
    const name = basename(program);
    const seen = await gate.observeExampleRefusals(join(program, "tsconfig.json"), compiler);
    if (!("count" in seen)) return `${name}: ${seen.panic ?? seen.unmeasured}`;
    const listed = limits.get(name) ?? 0;
    if (seen.count <= listed) return "";
    const why = seen.roots.map((root: { message: string }) => `\n    ${root.message}`).join("");
    return `${name} refuses ${seen.count} and tooling/gate/example-refusals lists ${listed}:${why}`;
  }),
);
const bad = lines.filter(Boolean);
if (bad.length) console.log(bad.join("\n"));
process.exitCode = bad.length ? 1 : 0;
