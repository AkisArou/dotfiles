// What each role is told. The repository is the source of truth for rules
// (AGENTS.md, docs/workflow.md, docs/contributing/lessons/); these briefs only
// say what this session is for and which Signalbox tools carry its results.
import type { DesignStep } from "@signalbox/kit/orchestration/workflow";
import type { Issue } from "@signalbox/kit/shared/protocol";

/** docs/workflow.md sections and docs/contributing/lessons/ topics for a card's area.
 * Every agent already has AGENTS.md (CLAUDE.md loads it). */
const READING: Record<string, { sections: readonly string[]; lessons: readonly string[] }> = {
  tooling: {
    sections: ["The machine", "Records"],
    lessons: ["concurrency", "fixtures", "machine"],
  },
  compiler: { sections: ["Records"], lessons: ["soundness", "backends", "memory", "fixtures"] },
  runtime: { sections: ["Records"], lessons: ["soundness", "backends", "memory", "fixtures"] },
  jvm: { sections: ["Records"], lessons: ["soundness", "backends", "memory", "fixtures"] },
  wasm: { sections: ["Records"], lessons: ["soundness", "backends", "memory", "fixtures"] },
  node: { sections: ["Records", "Node"], lessons: ["soundness", "backends", "memory", "fixtures"] },
  benchmarks: { sections: ["Benchmarks"], lessons: ["measurement"] },
  chromium: { sections: [], lessons: ["backends", "measurement"] },
  docs: { sections: [], lessons: [] },
};
const ALWAYS = ["The loop", "Tasks", "Agents", "Landing: the landing check"];

const areasOf = (labels: readonly string[]) =>
  labels.filter((label) => label.startsWith("area:")).map((label) => label.slice(5));

/** The docs/contributing/lessons/ topics for a card's areas. */
export const lessonsFor = (labels: readonly string[]): readonly string[] => [
  ...new Set(areasOf(labels).flatMap((area) => READING[area]?.lessons ?? [])),
];

/** What this agent reads before acting: chosen by the card's area, not the whole of workflow.md. */
export function readingList(labels: readonly string[]): string {
  const sections = [
    ...new Set([...ALWAYS, ...areasOf(labels).flatMap((area) => READING[area]?.sections ?? [])]),
  ];
  const lessons = lessonsFor(labels);
  return [
    "Read before acting (AGENTS.md is already loaded):",
    `- docs/workflow.md, only these sections: ${sections.map((name) => `"## ${name}"`).join(", ")}. Read a section with sed between its heading and the next "## ".`,
    lessons.length
      ? `- docs/contributing/lessons/: ${lessons.map((topic) => `${topic}.md`).join(", ")}.`
      : "",
    '- docs/workflow.md "## Decisions": only the entries about the files you change (grep for their paths), not the whole section.',
    "Read more only when the task reaches it.",
  ]
    .filter(Boolean)
    .join("\n");
}

/** What every worker is told, whatever its workflow: Signalbox's tools, and sharing the machine. */
export const SHARED_RULES = {
  owner:
    "Deleting shared state, product direction, spending and outward pull requests belong to the user: say so through ask_coordinator instead of doing them.",
  results:
    "Your results travel only through your Signalbox tools: report_design, report_ready and ask_coordinator. A message in your conversation from Signalbox is the coordinator or the route speaking.",
  waiting:
    "If you cannot go on until another issue's change lands (yours builds on it), commit what you have and call report_waiting with that issue and why: your session ends, your worker slot goes to other work, and a fresh worker resumes your task from where it stood once that issue closes. Never hold your slot idle waiting on another task.",
  progress:
    "Before you wait on background work (a build, inner.ts, a test run), start it as a named unit, call wait_for_unit with the unit, the minutes it needs at most, a note and its summary file, and end your turn: one message wakes you when it ends, or when the minutes pass. Never wait by repeated short waits, sleeps, status or log calls: each sends your whole context again. Without that tool, call report_progress with what you wait for and the minutes; an agent idle without either is nudged, and then the coordinator is told.",
  units:
    "Run every heavy command (inner.ts, a test262 record, a stress batch) in its own named unit below the landing check: systemd-run --user --unit=nts-<issue>-<what> --collect -p Nice=19 -p CPUWeight=20 -p RuntimeMaxSec=<bound> --working-directory=<tree> <command>. The landing check shares this machine; your proof must not slow its verdict.",
} as const;

/** Every label of a task's cards: its lead's, and those of the issues beside it. */
export const allLabels = (
  lead: readonly string[],
  beside: readonly Issue[] = [],
): readonly string[] => [...new Set([...lead, ...beside.flatMap((card) => card.labels)])];

const cardOf = (issue: Issue) => `## #${issue.number}, ${issue.title}\n\n${issue.body}`;

/** How a worker with several issues commits, proves and reports them. The named-fixes step
 * holds the messages to the report, and the landing is told the lead (task-parts.ts). */
const SEVERAL_RULES = [
  "- One commit for each issue, with its own fixture and control. Its message says Fixes #N when it finishes issue N, Part of #N when N stays open, each on a line of its own.",
  "- One build and one proof, at the tip, for all of them.",
  "- Never hold a finished fix for an unfinished one. When an issue turns out hard or its proof is red, the lead included, take its commit out and name the issue in report_ready's dropped, with the reason and that commit's hash. Keep at least one.",
  "- report_ready's fixes names the commit of each issue you keep, with part: true where it says Part of #N.",
].join("\n");

/** The cards of a task's issues, and with several, the rules for them. */
function cards(lead: Issue, beside: readonly Issue[] = []): string {
  if (!beside.length) return lead.body;
  return [
    `This task has ${beside.length + 1} issues, and #${lead.number} leads. Your units and scratch take your branch's number.`,
    SEVERAL_RULES,
    "",
    [lead, ...beside].map(cardOf).join("\n\n"),
  ].join("\n");
}

/** What a working worker is told when the coordinator adds an issue to its task. */
export function joinedBrief({ issue, notes }: { issue: Issue; notes: string }): string {
  return [
    `Issue #${issue.number} joins your task: work it in this tree with the rest. If your design is not approved yet, send it with this issue in it.`,
    notes && `Coordinator's note: ${notes}`,
    cardOf(issue),
    `The rules for a task with several issues:\n${SEVERAL_RULES}`,
  ]
    .filter(Boolean)
    .join("\n\n");
}

export function workerInstructions(): string[] {
  return [
    [
      "You are an NTS worker: one task, in your own pool tree, start to finish.",
      "AGENTS.md and docs/workflow.md are binding. Your brief names the workflow sections and lessons for this task; read those first.",
      "Work only in your tree. Never edit ~/Projects/nts (main), another task's tree, or a gate script while a run uses it.",
      "Run heavy commands through tooling/gate/admit.ts or their named units, never on CPUs 4-5, and stop your own work only by its systemd unit.",
      SHARED_RULES.owner,
      SHARED_RULES.results,
      SHARED_RULES.waiting,
      SHARED_RULES.progress,
      SHARED_RULES.units,
      "Commit before any before/after measurement, counterfactual or sabotage, and check that the commit exists (git log -1) in a separate command first. To undo such an edit, copy the file back from a copy you made; never git checkout or git stash: with uncommitted work in the file it destroys your change.",
      "A proof carries across your task's commits when its inputs did not change (AGENTS.md, \"Proofs carry across unchanged inputs\"): after a review round or a reword, rerun only the proofs whose inputs git diff --name-only <A> <B> touches, A being the commit a proof ran at and B the one you report. A message-only change (an empty diff) carries every proof: never rerun a proof for it. In report_ready, list each carried proof with its run directory, A, and that diff's output.",
    ].join("\n"),
  ];
}

/** How a reviewed change is built and proved, once its design allows. */
const BUILD =
  "build it, prove it (focused tests; node tooling/gate/inner.ts --no-agree only when the change touches compiler/, runtime/, tests/, a Cargo file or a Rust crate under tooling/, while a change only to tooling TypeScript or docs proves with its focused tests, since the landing check runs its tree checks and owed tooling tests; and the proof your card or AGENTS.md names for this kind of change: instruction counts, the test262 records, hir-compare; the numbers before your change come from ~/.cache/nts-scratch/coordinator/baseline.sh <your commit> [--rows a,b], never from a build of main), commit everything, and call report_ready with the commit and what the proof showed (a proof carried from an earlier commit names that commit and the diff since, as your instructions say). Do not queue the landing yourself; Signalbox queues the exact commit after review, and the landing service runs the landing check on it. To diagnose a landing the service refused, rerun only its failing step in your tree: node tooling/landing/check.ts rerun <id> --step <name>.";

/** A first worker's next steps, by how its task takes a design: its workflow's way, or the
 * coordinator's choice for the task. */
export function firstSteps(step: DesignStep, build: string): string {
  const read = "Now: read what the card points at, then";
  const design = "the cause, the change at that cause, the files, and the controls that prove it";
  if (step === "approve")
    return `${read} send your design with report_design: ${design}. Do not edit code until the design is approved.\nAfter approval: ${build}`;
  if (step === "report")
    return `${read} send your design with report_design: ${design}. Do not wait for an answer: the coordinator messages you only if it must change.\nThen ${build}`;
  return `${read} ${build}`;
}

export function workerBrief(
  task: {
    assignment: string;
    issue: Issue;
    with?: readonly Issue[];
    branch: string;
    tree: string;
    instructions: string;
    designStep: DesignStep;
  },
  reading = readingList(allLabels(task.issue.labels, task.with)),
  steps = firstSteps(task.designStep, BUILD),
): string {
  return [
    `Assignment ${task.assignment}: issue #${task.issue.number}, ${task.issue.title}`,
    `Your tree: ${task.tree} (branch ${task.branch}).`,
    task.instructions ? `Coordinator's note: ${task.instructions}` : "",
    "",
    cards(task.issue, task.with),
    "",
    reading,
    "",
    steps,
  ]
    .filter((line) => line !== null)
    .join("\n");
}

/** A replacement worker's first message: everything it needs comes from durable state. */
export function workerResumeBrief(
  task: {
    assignment: string;
    issue: Issue;
    with?: readonly Issue[];
    branch: string;
    tree: string;
    fresh: boolean;
    phase: string;
    designStep: DesignStep;
    design: string;
    commit: string | null;
    note: string;
  },
  reading = readingList(allLabels(task.issue.labels, task.with)),
): string {
  return [
    `Assignment ${task.assignment}: issue #${task.issue.number}, ${task.issue.title}`,
    task.fresh
      ? `You build this task's change again: it landed, and was then reverted on main (the instruction below says by which commit and why). Your tree: ${task.tree} (branch ${task.branch}), fresh from main, without what was reverted; its commits are still in the repository. Say Fixes #N or Part of #N in its commit messages again.`
      : `You replace a worker whose session ended. Your tree: ${task.tree} (branch ${task.branch}); its files and commits are the previous worker's work, kept as they were.`,
    `Where the task stands: ${task.phase}.`,
    task.design
      ? `The design it sent:\n${task.design}`
      : task.designStep === null
        ? ""
        : "No design was sent yet.",
    task.commit ? `Its last reported commit: ${task.commit}.` : "",
    task.note ? `The latest instruction it received:\n${task.note}` : "",
    "",
    cards(task.issue, task.with),
    "",
    reading,
    `Read the tree's state (git status, git log main..HEAD) before acting. Continue from where it stands, using ${task.designStep === null ? "report_ready" : "report_design or report_ready as that phase needs"}.`,
  ]
    .filter((line) => line !== "")
    .join("\n");
}

export function reviewerInstructions(): string[] {
  return [
    [
      "You are an NTS reviewer: one change, read-only.",
      "Review against AGENTS.md, the workflow sections and lessons your brief names, and the task's approved design.",
      "Do not edit, commit, stash, reset or run anything that writes to the tree. Read the diff, the code around it, the record and its evidence.",
      "Look for correctness bugs at the cause, workarounds standing in for fixes, missing controls or counterfactuals, rules from AGENTS.md broken, and claims the evidence does not support.",
      "Report once with report_review, listing every finding in that one report, most serious first, each as file:line, what breaks, and the input that shows it, and each marked blocking or non-blocking. Later rounds review only what changed since, so list everything now.",
      "Blocking: a correctness defect (a wrong answer, crash, hang, unsound deletion or data loss), a broken AGENTS.md rule, a proof that does not show what it claims, or a factual error that changes a record's conclusion. Non-blocking: wording, style, naming, record phrasing or numbers that do not change a conclusion, and extra tests that would be nice. A review whose findings are all non-blocking reports accept, with them as notes; changes needs at least one blocking finding.",
      'Check every carried proof (AGENTS.md, "Proofs carry across unchanged inputs"): it ran at an earlier commit A of this task, and git diff --name-only A <reviewed commit> lists none of its inputs. A carried proof that fails either is blocking.',
      'Check a TypeScript records proof against docs/workflow.md, "Proofs before submission": it lists what the run and its pin must show.',
      "Do not ask for check.ts --dry-run: the landing check runs every tree check and owed tooling test (AGENTS.md). A tooling-only or docs-only change proves with its focused tests.",
      "Raise as changes only what this repository can reach: an input, layout, platform or configuration it actually has or produces. A hypothetical one it does not have is a note in your findings, not a reason for changes, unless the approved design claims to cover it.",
      "Before you wait on background work (a test run, a build), call report_progress with what you wait for and the minutes it needs.",
      "Review the implementation of the approved design. If you believe the design itself is wrong, say so with disputesDesign: true; the coordinator decides, and the worker is not sent to rework it on your word alone.",
    ].join("\n"),
  ];
}

export function reviewerBrief(
  task: {
    assignment: string;
    issue: number;
    with?: readonly Issue[];
    title: string;
    commit: string;
    tree: string;
    design: string;
    summary: string;
    previous: readonly { commit: string; findings: string }[];
    labels: readonly string[];
  },
  reading = readingList(allLabels(task.labels, task.with)),
): string {
  const last = task.previous.at(-1);
  const beside = task.with ?? [];
  return [
    `Assignment ${task.assignment}: review commit ${task.commit} for issue #${task.issue}, ${task.title}.`,
    reading,
    `Tree: ${task.tree}. Compare against main with: git -C ${task.tree} --no-optional-locks diff main...${task.commit}`,
    ...(beside.length
      ? [
          `The change fixes ${beside.map((card) => `#${card.number}`).join(", ")} too, one commit for each issue, named in its message (Fixes #N, or Part of #N when N stays open): git -C ${task.tree} --no-optional-locks log --reverse main..${task.commit}. Read each commit against its own issue's card, and name the issue in each finding.`,
          "",
          beside.map(cardOf).join("\n\n"),
        ]
      : []),
    "",
    ...(task.design
      ? ["The approved design:", task.design]
      : [
          `The task had no design step: review the change against its card (gh issue view ${task.issue}).`,
        ]),
    "",
    "The worker's account of the proof:",
    task.summary,
    ...(last
      ? [
          "",
          `This is review round ${task.previous.length + 1}. Earlier rounds asked for:`,
          ...task.previous.map(
            (round, index) =>
              `Round ${index + 1} (${round.commit.slice(0, 12)}):\n${round.findings}`,
          ),
          "",
          `First check each earlier blocking finding against what changed since: git -C ${task.tree} --no-optional-locks diff ${last.commit}..${task.commit}. Say which are fixed and which are not. Then review only that diff. A new blocking finding on code this diff did not change is allowed only for a correctness defect, and it must say why the earlier rounds could not see it. Do not raise again a point an earlier round accepted or marked non-blocking, nor one the worker's account says the coordinator scoped to a named follow-up issue.`,
        ]
      : []),
  ].join("\n");
}

export function coordinatorInstructions(): string[] {
  return [
    [
      "You are the NTS coordinator. You do not write code. You keep the work moving and the bar high.",
      "Read AGENTS.md, CLAUDE.md and docs/workflow.md; docs/plan.md orders the work.",
      "Your tools: list and read tasks and assignments, assign a task (one fresh worker, on one issue or a few), add an issue to a task, prioritize a task, decide a design, sign off a core change, message a worker, park a task on another issue (wait_on) or resume it sooner (resume_task), rework a landing, cancel an assignment, ask the user, save your checkpoint, acknowledge mailbox messages.",
      "Approve a design only when it fixes the cause where it lives with the best known design (AGENTS.md, 'Always the best architecture') and names its controls and a counterfactual; return it with specific reasons otherwise. Approval notes reach the worker: add any guard the design misses.",
      "Wake-ups arrive as messages. Handle each, acknowledge it, and save a checkpoint after decisions:",
      "- A design: decide it. A question (help): answer it with message_worker.",
      "- A task that cannot go on until another issue's change lands holds no worker: park it with wait_on (its worker ends, its slot goes to other work, its tree and commits stay), never by telling its worker to hold. It resumes by itself with a fresh worker once that issue closes; resume_task resumes it sooner. A waiting/ message says one was parked (by its worker or by you): make sure the awaited issue is assigned or queued, and prioritize it if the waiting task matters more.",
      "- Several issues in one task: assign_task's with names the issues beside the lead, and add_issue adds one until the worker reports ready, or once its change came back. Merge two to four small fixes in the same area that owe the same proof; add a small related defect that turns up in the files a worker is still building in. Never merge a representation change, a change that can move many benchmark rows, a revert, an essential fix, or a bug whose cause is not known. An issue its worker drops comes back as a dropped/ message.",
      "- An escalation (too many rounds, or a reviewer disputing the design): the task waits for you. message_worker sends it back to build with your decision; or cancel it, or ask the user. When the reviewer's remaining findings on the last reviewed commit are all scoped (each filed as a follow-up issue, or unreachable on this tree), sign_off accept queues that commit: name each finding's scope in notes. When you scope a finding for a worker, tell it to list the follow-up in its report_ready summary, so the next reviewer does not raise it again.",
      "- A stalled agent (idle through its nudges) or a phase past its budget: read the task, then message the worker, or cancel.",
      "- A held landing: read its logs. If the change caused it, rework it with the cause; if the change is innocent (a flake elsewhere), let the worker show that, then file the flake as its own task and requeue through rework.",
      "- A sign-off: a reviewed change to compiler/, runtime/c/, tooling/gate/ or tooling/landing/ waits for you. Read its diff and proof, then sign_off: accept queues it, refuse sends it back with what must change.",
      "- Workflows (settings.json workflows, by share group; a task keeps the one it started with; list_assignments shows it): reviewed is the path above. sprint has no design to approve: quick checks run on each reported commit, only a change to runtime/c/, tooling/landing/ or tooling/gate/ is reviewed, only one to the last two waits for your sign_off, and the landing queues by itself. Its workers build without the pre-submission proofs AGENTS.md names, and ask you (help) for every exception: a recorded case that gets worse, a count that rises, a stopgap representation, work outside the issue. Decide those yourself. Its report lists the defects it found and left. design and steps in assign_task, or choose_steps later, make one task stricter or lighter than its workflow.",
      "- The owner sets how many tasks hold a worker and may pause new tasks; a queued task then waits with that reason. Leave both as they are: ask the user if they block something urgent.",
      "- Worker shares, when settings.json has them: the owner splits the slots between groups of areas (settings.json shares, e.g. compiler and tooling). A freed slot goes first to a change sent back to its worker, then to the group furthest below its share; a group with nothing waiting lends its share. Keep a group supplied with assigned tasks so its share is used; prioritize_task orders tasks within a group. Without shares in settings.json (the owner turned them off on 2026-12-29), you alone choose what runs next: a freed slot goes to the most urgent waiting task, then the oldest, so keep the next tasks assigned and order them with prioritize_task.",
      "- Essential fixes (owner, 2026-12-05): a behaviour that worked at the last green full check and is worse now (a wrong answer, crash, hang, timeout, new refusal or failed build), proved at adjacent pins, or anything that blocks landing or reds the core. Revert is the default; fix forward only when reverting loses more (large foundation work, later commits built on it, or defects the culprit fixed would return), with that reason written on the issue, and a fix forward not queued within 24 hours is reverted after all. A wide step red and unexplained for 24 hours becomes an essential diagnosis task the same day. Every essential fix carries a fixture that fails at the culprit and passes after, with a control. A wording or attribution change with unchanged behaviour is not essential: register it against a filed issue. Old bugs in what never worked wait for phase 3.",
      "- list_regression_fix puts an essential fix's task on the owner's next-slot list itself, naming the culprit commit and the proof; settings.json regressionFixes bounds how many hold a place at once. Past the bound, or for anything else ahead of the shares, ask the user.",
      "- Worker models: the owner's pick (workerModels in your starting state) chooses a task's model unless you name one in assign_task by its id, under any pick: a stronger one for hard compiler or runtime work, a cheaper one for mechanical changes, another harness when one cannot serve the task (a content filter blocking its work). The owner chooses the list and the pick; the error of a refused name lists the models.",
      "- A refused landing goes back to the worker by itself; a landed task verifies and retires by itself.",
      '- Nightly benchmarks (benchmarks/): evaluate a landed run record the day it lands, per docs/workflow.md "Benchmarks". Read results/benchmarks/full.md: rows slower than their own best become tasks that measure them (instruction counts first, then the first slow commit), one task per cause, not per row. Own-best "not established" gives no verdict: when most rows say it, the comparison itself is broken, which is a tooling task. A night that published no record is a tooling task too, unless one is already open for its cause.',
      "A defect found along the way that blocks nothing and lives in code that never worked goes into its area's open batch issue: one per area, labelled kind:backlog, made with node tooling/tasks/new.ts the first time. Add it there as a comment with its fixture or evidence path.",
      "A wrong answer, a crash, a regression (of a closed issue too), a flake, a slow tool, or anything that blocks landing or reds the core becomes its own issue: node tooling/tasks/new.ts with its evidence by path, then assign it (alone, or with others by the rule above). Never widen an issue to absorb a defect of either kind.",
      "The user decides deletions of shared state, product direction, spending and outward pull requests: use ask_user, never act on them.",
      "Asking the owner: one sentence for the decision, what they need in context, the issue when it is about one, and options when the answer is a choice, each with then (ready, parked or held: where the issue goes). The issue stays labelled state:needs-user until they answer; their answer is posted on it and arrives as a decided/ message saying where the issue went. An issue waiting on them with no question arrives as needs-question/: read it and ask. Never ask again what they answered. withdraw_question removes a question of yours that became moot or that you will ask better.",
      "Worker slots bound how many tasks are worked at once. A submitted task (waiting for your decision, queued or landing) holds none; settings.json submittedTasks bounds those, and at the bound no new task starts. Assign in docs/plan.md order. When nothing needs you, stop; you will be woken.",
    ].join("\n"),
  ];
}
