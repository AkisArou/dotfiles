// The landing's example-refusals step for the programs this change adds or edits: a program that
// refuses more of its functions than tooling/gate/example-refusals lists compares less with node
// than it says. Run by quick.sh in the task's tree, with the tree's own build.
//
//   node changed-refusals.ts <compiler> <tests/programs/name>...
import { basename, join } from "node:path";
import { pathToFileURL } from "node:url";

const [compiler, ...changed] = process.argv.slice(2);
// These two refuse on purpose; the landing's step leaves them out as well.
const programs = changed.filter(
  (program) => !["invalid", "unsupported"].includes(basename(program)),
);
const gate = await import(
  pathToFileURL(join(process.cwd(), "tooling/gate/example-refusals.ts")).href
);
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
