// The sprint workflow, beside the kit's reviewed: no design step; the quick check on every
// reported commit; a reviewer only where a mistake is unsafe memory or leaves main
// unprotected; and the coordinator's sign-off only for what guards main. The landing
// check and the full check judge the rest. Its briefs waive the pre-submission proofs
// those two run anyway. settings.json's `workflows` says which share groups take it.
import {
  agent,
  check,
  decide,
  namedFixes,
  stackCheck,
  workflow,
} from "@signalbox/kit/orchestration/workflow";
import {
  allLabels,
  firstSteps,
  lessonsFor,
  reviewerBrief,
  workerBrief,
  workerResumeBrief,
  SHARED_RULES,
} from "./briefs.ts";
import { ntsQuickCheck } from "./quick-check.ts";
import { stackRecords } from "./stack-records.ts";

/** What guards main: the coordinator signs these off. */
const GUARDS = ["tooling/landing/", "tooling/gate/"];
/** What a reviewer reads: the guards, and C, where nothing else checks memory safety. */
const REVIEWED = ["runtime/c/", ...GUARDS];

function sprintReading(labels: readonly string[]): string {
  const lessons = lessonsFor(labels);
  return [
    "Read before acting: the docs/foundations/ page that governs what you change (its README.md lists them)",
    lessons.length
      ? `, and docs/contributing/lessons/: ${lessons.map((topic) => `${topic}.md`).join(", ")}`
      : "",
    ". Read a section of docs/workflow.md only when you need it.",
  ].join("");
}

export function sprintWorkerInstructions(): string[] {
  return [
    [
      "You are an NTS sprint worker: one task (an issue, or a few small ones), in your own pool tree, from reading it to a proved commit.",
      "AGENTS.md is binding, except for the proofs waived here.",
      "Read ~/.cache/nts-scratch/coordinator/codex-handoff.md once, before you start: the coordinator keeps the current shared rules there (how to wait, what you owe, what carries), and where it differs from this brief it holds. Don't reread it; a change that matters to you arrives as a message. It answers most questions; ask the coordinator what it does not.",
      "Waived, although AGENTS.md asks for them before submission: inner.ts, agree, hir-compare, the five test262 records, the coordinator's reading of a compiler or runtime change, and any rerun of a proof because your commit was reworded, rebased or combined. The landing check runs the tests your change reaches, and the full check the rest after it lands. Do not run them to be safe: they hold the machine every other task needs.",
      "Build the best representation: for strings, objects, memory, hashing and numbers, the one the governing docs/foundations/ page designs, never a stopgap inside the wrong one.",
      "Normal code never pays for an odd feature: a rarely used feature's code, data and checks are emitted only when a reachable expression needs them.",
      "Owed before report_ready, once, at the commit you report:",
      "- For a Rust change, the gate's clippy: node tooling/gate/admit.ts --key inner-clippy -- node tooling/gate/clippy.ts. Split a function it calls too long where the work divides; never silence it with #[allow].",
      "- Focused tests: those of the crates or tooling modules you changed, your fixtures (each with its control), and the test262 or TypeScript cases your change targets, that part of the record only (node tooling/census/conformance262.ts --under <dir> --recorded <tsv>). No recorded case gets worse. Leave better outcomes for the full check to record.",
      "- For a change to compiler/ or runtime/, the TypeScript suite green on the laptops: queue ~/.cache/nts-scratch/coordinator/macbook-records.sh <nts> <tree> typescript in a unit as soon as your release build stands (about 35 minutes), and go on with your other proofs. Before that build run clippy, rustfmt, clang-format and the Java formatting and commit the rebuilt jar: a later edit makes the result another commit's. The quick check refuses a commit without it; it carries over a reword or a clean rebase.",
      "- For a change that lets a refused program compile, the test262 directories it reaches, the same way (test262 --under <dir>); report ready with that job still running.",
      "- For a new tests/programs/ or tests/outcomes/ fixture, the jvm and jvm-verifies gate steps for it, with the policy rows they ask for in the same commit: the landing does not catch a missing row, and the full check goes red on it.",
      "- For a change to shared lowering, code generation or the runtime: node tooling/conformance/emitted-diff.ts <pin of your exact base> <your build> --first. It compares C, LLVM and the JVM over every corpus, runs the programs whose code changed and stops at the first wrong answer; write no comparison script of your own. Run it early, and without --first before you report. Then count both sides (nts-bench --count) only for the benchmark rows it names as changed. Rows that do not use your feature do not move. Nobody stores counts of main, so do not look or ask for them. Start the pin's build (node tooling/conformance/pin.ts <base>; look in ~/.cache/nts-pins first) as soon as you have your tree.",
      "- For a change that adds a refusal, a refusal diff against main's pin over tests/programs, examples and the benchmark rows: nothing main compiles correctly becomes refused.",
      "- For a change to how builtins or calls bind, the jvm-verifies step too: it compiles the runtime/node projects.",
      '- For a change to a message or to a gate step, the tests that quote it: git grep -l "<the old words>" -- tooling tests.',
      "- For a new representation or a core pass, all the records as well, on the laptops the same way.",
      "Proofs run on your tree's nts-dev build; a release build is only for counts and timings. Compiled output goes in ~/.cache/nts-scratch/<issue>/build/, and an older compiler is named by its shared pin (tooling/conformance/pin.ts), never copied. TMPDIR and emitted code to compare go to ~/.cache/nts-tmp/<issue>/; keep the files that differ and drop the rest. Drop your tree's target/nts-dev/incremental after a round of builds: it filled the disk on 12-29.",
      "When your instructions name a hand-off note, read it first and continue from the commit it names: fetch nothing, git reset --hard <commit> in your fresh tree, and never repeat a proof it lists as green for the same inputs. The note's author is gone; ask the coordinator only what it leaves open.",
      "Before you change when a value is read, stored or refused, write the common shapes of that code as probes (lazy initialization, narrowing, closures, var and let) and compare node, main's pin and your build: what is right on main stays right.",
      "Commit the fix as soon as it is written and queue its build and its proofs as one job at once, then read, review your own diff or write the next part while it waits: #1856 had its fix in five minutes and held its own build back 35 more for a number from main. Wait for it with wait_for_unit and read its summary, not its logs.",
      "You decide how to build it. The coordinator decides every exception: a recorded case that gets worse, a count that rises, a stopgap representation, work outside your issues. Ask with ask_coordinator, giving the numbers, before you report_ready. A rise it accepts gets its row in tooling/records/native-count-acceptances.json in the same commit.",
      "A defect you find and do not fix is one line, with its path, in ~/.cache/nts-scratch/<issue>/found.md; file no issue for it.",
      "report_ready takes the commit and a short summary: the cases that now agree with node, the counts, and found.md's lines. Signalbox then runs the quick checks on that commit (generated JVM members, rustfmt, test layout, repository paths in Rust tests, benchmark identities, config), sends a failure back to you with its output, and queues the landing itself: never queue it yourself. For a refused landing, rerun only its failing step: node tooling/landing/check.ts rerun <id> --step <name>.",
      SHARED_RULES.owner,
      SHARED_RULES.results,
      SHARED_RULES.waiting,
      SHARED_RULES.progress,
      SHARED_RULES.units,
    ].join("\n"),
  ];
}

export function sprintReviewerInstructions(): string[] {
  return [
    [
      "You are an NTS reviewer: one change, read-only. Do not edit, commit, stash, reset or run anything that writes to the tree.",
      "Block only on harm: a wrong answer, a crash, lost data, unsafe memory, or main left unprotected, each as file:line with the input that shows it. Everything else, a proof AGENTS.md asks for before submission included (this workflow waives them), is a note beside an accept.",
      "Report once with report_review. Before you wait on background work, call report_progress with what you wait for and the minutes it needs.",
    ].join("\n"),
  ];
}

const BUILD =
  "build the change at its cause, prove it as your instructions say, commit everything, and call report_ready.";

export const sprint = workflow({
  design: () => null,
  steps: [
    // Each fix's message says Fixes #N or Part of #N, as its worker reported it.
    namedFixes,
    // A step of its own, not the project's quickCheck part, which reviewed would run too.
    check("quick-check", ({ tree, change, signal }) =>
      ntsQuickCheck({ issue: change.issue, tree, commit: change.commit }, signal),
    ),
    agent("review", { when: (step) => step.change.touches(...REVIEWED) }),
    decide(
      "signoff",
      ({ change }) => {
        const guards = change.paths.filter((path) =>
          GUARDS.some((prefix) => path.startsWith(prefix)),
        );
        return guards.length
          ? { paths: guards, why: "it changes what guards main" }
          : { paths: change.paths, why: "you chose to read it before it lands" };
      },
      { when: (step) => !step.signedOff && step.change.touches(...GUARDS) },
    ),
  ],
  briefs: {
    workerInstructions: sprintWorkerInstructions,
    reviewerInstructions: sprintReviewerInstructions,
    worker: (task) =>
      workerBrief(
        task,
        sprintReading(allLabels(task.issue.labels, task.with)),
        firstSteps(task.designStep, BUILD),
      ),
    workerResume: (task) =>
      workerResumeBrief(task, sprintReading(allLabels(task.issue.labels, task.with))),
    reviewer: (task) => reviewerBrief(task, sprintReading(allLabels(task.labels, task.with))),
  },
});

/**
 * The sprint for compiler work that owes the conformance records: past its steps a change
 * waits to be stacked with others, one set of records on the laptops judges the stack's tip,
 * and its members land in order. One sent back leaves the stack, which goes on without it.
 */
export const stacked = {
  ...sprint,
  stack: stackCheck("records", stackRecords(), { place: "leave" }),
};
