// NTS benchmark and conformance projections, ported from ~/.config/signalbox/nts/records.ts.
import { ago, cellText, moment } from "./model.ts";
import type { Behind, Gauge, Report, Source, Table, TableCell } from "./model.ts";
import {
  caseHistoryTable,
  caseProgress,
  changesTable,
  progressTable,
  ratioOf,
  regressionCount,
} from "./bench-history.ts";
import type { History, Run } from "./bench-history.ts";

type Backend = "c" | "llvm" | "jvm";
const BACKENDS: readonly Backend[] = ["c", "llvm", "jvm"];
const NAME: Readonly<Record<Backend, string>> = { c: "C", llvm: "LLVM", jvm: "JVM" };
const COMPARATORS = ["node", "Bun JIT", "Bun AOT", "ScriptC"] as const;
type Comparator = (typeof COMPARATORS)[number];
/** SUSPECT (version 3): a peak-RSS comparison whose column does not grow with input; never ranked. */
type Kind = "WON" | "SHORT" | "LOSS" | "TIE" | "UNAVAILABLE" | "NOT_COMPARABLE" | "SUSPECT";

interface Verdict {
  readonly kind: Kind;
  readonly ratio: number | null;
  readonly tolerance: number | null;
}

/** What `summary.ts benchmarks` prints. */
export interface BenchmarksSummary {
  readonly run: {
    readonly id: string;
    readonly startedAt: string;
    readonly finishedAt: string;
    readonly compiler: { readonly commit: string };
    readonly machine: {
      readonly conditions: {
        readonly cpu?: string;
        readonly sibling?: number;
        readonly start?: { readonly load?: string; readonly memoryAvailableBytes?: number };
      };
    };
    readonly comparators: Readonly<
      Record<string, { readonly version: string; readonly commit: string | null } | null>
    >;
  } | null;
  readonly counts: Readonly<
    Record<Backend, Readonly<Record<Comparator, Readonly<Partial<Record<Kind, number>>>>>>
  > | null;
  readonly rows: readonly {
    readonly name: string;
    /**
     * Version 3: what the row measures; its ratios are of bytes on a peak-RSS row, and
     * (version 4) of shipped file bytes on an executable-size row.
     */
    readonly kind?: "throughput" | "launch" | "peak-rss" | "executable-size";
    readonly backends: Readonly<
      Record<
        Backend,
        { readonly versus: Readonly<Record<Comparator, Verdict>>; readonly slowerThanBest: boolean }
      >
    >;
  }[];
}

interface Outcomes {
  readonly cases?: number;
  readonly outcomes?: Readonly<Record<string, number>>;
  readonly pending?: number;
  readonly commit?: string | null;
}

/** What `summary.ts conformance` prints. */
export interface ConformanceSummary {
  readonly backends: Readonly<
    Record<
      Backend,
      {
        readonly test262?: Outcomes & {
          readonly slices: Readonly<Record<string, Outcomes & { readonly under: string }>>;
          /** The cases a backend runs, and the parse and resolution negatives the frontend judges once, on C; absent without the test262 checkout. */
          readonly runtime?: Outcomes;
          readonly frontend?: Outcomes;
        };
        readonly typescript?: Outcomes;
        readonly benchmarks?: Outcomes & { readonly scopes: Readonly<Record<string, Outcomes>> };
        readonly benchmarkRuns?: Outcomes;
        readonly dex?: Outcomes;
      }
    >
  >;
  /**
   * The whole test262 suite, from the census reports of the newest wide run whose census
   * steps passed (nts #1592; before it, the last green wide run); absent before one kept
   * a report.
   */
  readonly census?: {
    readonly run: string;
    readonly commit: string;
    readonly at: string;
    /** That wide run's own verdict (#1592): a red run's census can still have passed. */
    readonly verdict?: "green" | "red";
    readonly backends: Readonly<
      Partial<
        Record<
          Backend,
          CensusTotals & {
            readonly slices: Readonly<Record<string, CensusTotals & { readonly under: string }>>;
          }
        >
      >
    >;
    /** The test262 directories no report covers, with their file counts: `test/intl402`. */
    readonly unmeasured: Readonly<Record<string, number>>;
  };
}

/** A census report's counts, or a backend's directories' together (tooling/census/census-report.ts). */
interface CensusTotals {
  readonly selected: number;
  readonly cases: number;
  readonly attempted: number;
  readonly outcomes: Readonly<
    Record<"pass" | "fail" | "refused" | "unsupported" | "no-verdict", number>
  >;
  readonly negativesAccepted: number;
  readonly notAttempted: Readonly<Record<string, number>>;
  readonly refused: Readonly<Record<string, number>>;
  readonly degraded: boolean;
}

export const BENCHMARKS = "nts-benchmarks";
export const CONFORMANCE = "nts-conformance";
export const BENCHMARK_TABLES = [
  "bench-progress",
  "bench-changes",
  "bench-run",
  "bench-counts",
  "bench-rows",
];
export const CONFORMANCE_TABLES = ["conformance-suite", "conformance"];

const HOUR = 3_600_000;
const DAY = 24 * HOUR;
const short = (commit: string | null | undefined) => commit?.slice(0, 12) ?? "?";

/** The full check's newest benchmark night, as its status says it. */
export interface Night {
  readonly at: string;
  readonly result: string;
  readonly measured: boolean;
}
/** What the Benchmarks page knows beside the summary: how far main has moved past the newest run, and the full check's newest night. */
export interface BenchmarksContext {
  readonly behind?: Behind;
  readonly night?: Night | null;
  /** Why the full check's status could not be read. */
  readonly problem?: string;
}

/**
 * The newest complete run, which every number on the Benchmarks page is of. The full
 * check measures a night, so two days is late and a week very late; a later night that
 * kept no run, or one whose results have not landed yet, is said beside it.
 */
function newestRun(
  summary: BenchmarksSummary,
  context: BenchmarksContext,
  now: number,
): Source | undefined {
  const run = summary.run;
  if (!run) return undefined;
  const finished = Date.parse(run.finishedAt);
  const night = context.night;
  const later = night && Date.parse(night.at) > finished ? night : undefined;
  const note = later
    ? `Night ${moment(Date.parse(later.at), now)}: ${later.measured ? "measured, not landed yet" : "no run"} (${later.result})`
    : context.problem;
  return {
    what: "Benchmark run (newest complete)",
    commit: run.compiler.commit,
    ...(context.behind ? { behind: context.behind } : {}),
    at: finished,
    late: 2 * DAY,
    stale: 7 * DAY,
    ...(note ? { note } : {}),
  };
}
const VERDICT_COLOR: Readonly<Partial<Record<Kind, "green" | "yellow" | "red" | "gray">>> = {
  WON: "green",
  SHORT: "yellow",
  LOSS: "red",
  UNAVAILABLE: "gray",
  NOT_COMPARABLE: "gray",
  SUSPECT: "gray",
};

/**
 * A case as its row names it: a launch, peak-memory or executable-size row says so
 * (its ratios are of one launch, or of bytes).
 */
function caseCell(row: BenchmarksSummary["rows"][number]): TableCell {
  if (row.kind === "peak-rss") return { text: `${row.name} · peak memory`, color: "blue" };
  if (row.kind === "executable-size")
    return { text: `${row.name} · executable size`, color: "blue" };
  if (row.kind === "launch") return { text: `${row.name} · launch`, color: "blue" };
  return row.name;
}

/** C's time over C++'s in the newest run, where the case is written in C++: no verdict, only how close. */
function ownLanguageCell(runs: readonly Run[], name: string): TableCell {
  const each = runs.at(-1)?.cases.get(name);
  const ratio = each && ratioOf(each, "nts C", "C++");
  return ratio === undefined ? { text: "—", color: "gray" } : ratio.toFixed(2);
}

function ratioCell(verdict: Verdict | undefined): TableCell {
  if (!verdict || verdict.ratio === null)
    return { text: verdict?.kind === "NOT_COMPARABLE" ? "n/c" : "—", color: "gray" };
  const color = VERDICT_COLOR[verdict.kind];
  return {
    text: verdict.ratio.toFixed(2),
    ...(color ? { color } : {}),
    ...(verdict.kind === "LOSS" ? { bold: true } : {}),
  };
}

/** The run's identity and conditions: what the numbers are of, and how old they are. */
function runTable(summary: BenchmarksSummary, now: number): Table {
  const run = summary.run;
  if (!run)
    return {
      id: "bench-run",
      title: "No complete benchmark run kept",
      columns: [
        { key: "what", label: "" },
        { key: "state", label: "" },
      ],
      rows: [],
    };
  const age = now - Date.parse(run.finishedAt);
  const conditions = run.machine.conditions;
  const comparator = (name: string) => run.comparators[name]?.version ?? "not run";
  return {
    id: "bench-run",
    title: "Newest run",
    columns: [
      { key: "what", label: "" },
      { key: "state", label: "" },
    ],
    rows: [
      {
        what: "finished",
        state: {
          text: moment(Date.parse(run.finishedAt), now),
          ...(age > 7 * DAY
            ? { color: "red" as const }
            : age > 2 * DAY
              ? { color: "yellow" as const }
              : {}),
        },
      },
      { what: "compiler", state: short(run.compiler.commit) },
      {
        what: "against",
        state: COMPARATORS.map((name) => `${name} ${comparator(name)}`).join(" · "),
      },
      {
        what: "conditions",
        state: `CPU ${conditions.cpu ?? "?"} with sibling ${conditions.sibling ?? "?"} idle; load at the start ${conditions.start?.load?.split(" ").slice(0, 3).join(" ") ?? "?"}`,
      },
    ],
  };
}

/** Each backend against each comparator: how many rows it won, tied, fell short on, lost. */
function countsTable(summary: BenchmarksSummary): Table {
  const counts = summary.counts;
  const number = (value: number | undefined, color?: "red" | "green"): TableCell =>
    value ? (color ? { text: String(value), color } : value) : "";
  return {
    id: "bench-counts",
    title: "Verdicts per comparator (short: not 0.8× node or Bun JIT)",
    columns: [
      { key: "backend", label: "backend" },
      { key: "versus", label: "against" },
      { key: "won", label: "won", align: "right" },
      { key: "tie", label: "tie", align: "right" },
      { key: "short", label: "short", align: "right" },
      { key: "lost", label: "lost", align: "right" },
      { key: "none", label: "not ranked", align: "right" },
    ],
    rows: counts
      ? BACKENDS.flatMap((backend) =>
          COMPARATORS.map((versus) => {
            const kinds = counts[backend]?.[versus] ?? {};
            return {
              backend: NAME[backend],
              versus,
              won: number(kinds.WON, "green"),
              tie: number(kinds.TIE),
              short: number(kinds.SHORT),
              lost: number(kinds.LOSS, "red"),
              none: number(
                (kinds.UNAVAILABLE ?? 0) + (kinds.NOT_COMPARABLE ?? 0) + (kinds.SUSPECT ?? 0),
              ),
            };
          }),
        )
      : [],
  };
}

/** Every case, worst first: each backend's ratio to node, C's to Bun AOT and ScriptC, and which are slower than their own best. */
function rowsTable(summary: BenchmarksSummary, runs: readonly Run[] = []): Table {
  const worst = (row: BenchmarksSummary["rows"][number]) =>
    Math.max(...BACKENDS.map((backend) => row.backends[backend]?.versus.node?.ratio ?? 0));
  return {
    id: "bench-rows",
    title: "Cases (nts time / comparator's; worst vs node first)",
    key: "case",
    columns: [
      { key: "case", label: "case" },
      { key: "c", label: "C/node", align: "right" as const },
      ...(runs.length
        ? [
            { key: "noise", label: "C noise", align: "right" as const },
            { key: "since", label: "C change", align: "right" as const },
            { key: "trend", label: `C/node, last ${runs.length} runs` },
          ]
        : []),
      ...BACKENDS.filter((backend) => backend !== "c").map((backend) => ({
        key: backend,
        label: `${NAME[backend]}/node`,
        align: "right" as const,
      })),
      { key: "aot", label: "C/Bun AOT", align: "right" },
      { key: "scriptc", label: "C/ScriptC", align: "right" },
      ...(runs.length ? [{ key: "cpp", label: "C/C++", align: "right" as const }] : []),
      { key: "slower", label: "slower than its best" },
    ],
    // Enter on a case shows its last runs.
    ...(runs.length
      ? {
          details: Object.fromEntries(
            summary.rows.flatMap((row) => {
              const history = caseHistoryTable(runs, row.name);
              // Keyed as the row's case cell reads, which names the row.
              return history ? [[cellText(caseCell(row)), history]] : [];
            }),
          ),
        }
      : {}),
    rows: [...summary.rows]
      .sort((a, b) => worst(b) - worst(a))
      .map((row) => {
        const slower = BACKENDS.filter((backend) => row.backends[backend]?.slowerThanBest).map(
          (backend) => NAME[backend],
        );
        const progress = runs.length ? caseProgress(runs, row.name) : undefined;
        const change = progress?.change;
        return {
          case: caseCell(row),
          ...Object.fromEntries(
            BACKENDS.map((backend) => [backend, ratioCell(row.backends[backend]?.versus.node)]),
          ),
          ...(runs.length
            ? {
                noise: progress?.band ?? "—",
                since: change
                  ? {
                      text: `${change.factor >= 1 ? "+" : "−"}${Math.abs((change.factor - 1) * 100).toFixed(1)}%`,
                      ...(change.beyondNoise
                        ? { color: change.factor > 1 ? ("red" as const) : ("green" as const) }
                        : { color: "gray" as const }),
                    }
                  : "—",
                trend: progress?.trend
                  ? { text: progress.trend, color: "cyan" as const, series: progress.series }
                  : "",
              }
            : {}),
          aot: ratioCell(row.backends.c?.versus["Bun AOT"]),
          scriptc: ratioCell(row.backends.c?.versus.ScriptC),
          ...(runs.length ? { cpp: ownLanguageCell(runs, row.name) } : {}),
          slower: slower.length ? { text: slower.join(", "), color: "yellow" } : "",
        };
      }),
  };
}

/**
 * The benchmarks' gauges: how old the newest complete run is (the full check
 * runs them nightly, so two days wants a look and a week is late), the rows
 * slower than their own best, and the rows lost to node.
 */
export function benchmarkGauges(summary: BenchmarksSummary, now: number): Gauge[] {
  const section = "benchmarks";
  const run = summary.run;
  if (!run)
    return [
      {
        id: "run",
        label: "newest run age",
        section,
        value: 0,
        text: "none kept",
        state: "red",
        why: "results/benchmarks/runs/ holds no complete run",
      },
    ];
  const slower = summary.rows.flatMap((row) =>
    BACKENDS.filter((backend) => row.backends[backend]?.slowerThanBest).map(
      (backend) => `${row.name} (${NAME[backend]})`,
    ),
  );
  const lost = BACKENDS.map(
    (backend) => [backend, summary.counts?.[backend]?.node?.LOSS ?? 0] as const,
  );
  return [
    {
      id: "run",
      label: "newest run age",
      section,
      value: Math.round(((now - Date.parse(run.finishedAt)) / DAY) * 10) / 10,
      unit: "days",
      limits: { amber: 2, red: 7 },
      why: `${run.id} (node ${run.comparators["node"]?.version ?? "?"})`,
    },
    {
      id: "slower",
      label: "slower than own best",
      section,
      value: slower.length,
      limits: { amber: 1 },
      ...(slower.length ? { why: slower.join(", ") } : {}),
    },
    {
      id: "lost",
      label: "lost to node",
      section,
      value: lost.reduce((sum, [, count]) => sum + count, 0),
      text: lost.map(([backend, count]) => `${NAME[backend]} ${count}`).join(", "),
      why: "goal: beat node on every row",
    },
  ];
}

/** What a record's outcomes other than passing come to: `wrong 390 · runtime-abort 224`. */
const failing = (outcomes: Readonly<Record<string, number>> | undefined) =>
  Object.entries(outcomes ?? {})
    .filter(([kind]) => kind !== "pass")
    .sort(([, a], [, b]) => b - a)
    .map(([kind, count]) => `${kind} ${count}`)
    .join(" · ");

const total = (outcomes: Readonly<Record<string, number>> | undefined) =>
  Object.values(outcomes ?? {}).reduce((sum, count) => sum + count, 0);

/** Why a case was not attempted, in a word: the census's harness cause (`scope:initial-lane:no-strict`) as the tab names it. */
function unattempted(cause: string): string {
  if (cause === "scope:initial-lane:no-strict") return "sloppy-only";
  if (cause === "scope:initial-lane:raw") return "raw";
  if (cause === "harness:$262") return "$262";
  if (cause.startsWith("include:")) return "missing include";
  return "harness gap";
}

/** A refused case's family, in a word: what stopped it building. */
const REFUSED: Readonly<Record<string, string>> = {
  "lowering (NTS1xxx)": "lowering",
  "checker (TS)": "checker",
  "backend/verifier (NTS2xxx)": "backend",
  "negative test, rejected by no evidence code": "negative, no evidence code",
};

/** Counts regrouped under shorter names, largest first: `2687 sloppy-only · 450 $262`. */
function grouped(counts: Readonly<Record<string, number>>, name: (key: string) => string): string {
  const by = new Map<string, number>();
  for (const [key, n] of Object.entries(counts)) by.set(name(key), (by.get(name(key)) ?? 0) + n);
  return [...by]
    .sort(([a, m], [b, n]) => n - m || a.localeCompare(b))
    .map(([key, n]) => `${n} ${key}`)
    .join(" · ");
}

/** A full-check run that checks records: its commit, verdict and each step's verdict. */
export interface CheckRun {
  readonly commit: string;
  readonly at: string;
  readonly verdict: "green" | "red" | "held";
  readonly failed: readonly string[];
  /** Why a held run was held. */
  readonly reason?: string;
  readonly behind?: Behind;
  /** Each step's verdict, from the run's summary.tsv; absent when the run kept none. */
  readonly steps?: Readonly<Record<string, string>>;
}
/** What came of a run in words: its verdict, and the steps that failed or why it was held. */
const outcome = (run: CheckRun) =>
  `${run.verdict}${run.failed.length ? ` (${run.failed.join(", ")})` : run.reason ? ` (${run.reason})` : ""}`;
/** What the Conformance page knows beside the summary: the full check's runs that check its numbers. */
export interface ConformanceContext {
  /** The core's last run: it checks every record but dex and the JVM's benchmark runs. */
  readonly core?: CheckRun | null;
  /** The wide steps' last run: the census, dex and the JVM's benchmark runs. */
  readonly wide?: CheckRun | null;
  /** How far main has moved past the census's commit. */
  readonly censusBehind?: Behind;
  /** Why the full check's status could not be read. */
  readonly problem?: string;
}

/**
 * The census: the newest wide run whose test262 census steps passed, whatever its other
 * steps did (nts #1592), with that run's own verdict; before #1592, which names no
 * verdict, the last green wide run. The wide steps run on `verified` a few times a day,
 * so two days is late and a week very late; a newer wide run whose census is not shown
 * is said beside it.
 */
function censusLabel(census: NonNullable<ConformanceSummary["census"]>): string {
  return census.verdict === undefined
    ? "last green wide run"
    : `newest wide run with a passing census, the run ${census.verdict}`;
}
function censusSource(
  census: NonNullable<ConformanceSummary["census"]>,
  context: ConformanceContext,
  now: number,
): Source {
  const wide = context.wide;
  const note =
    wide && wide.verdict !== "green" && Date.parse(wide.at) > Date.parse(census.at)
      ? `Newer wide run ${short(wide.commit)} ${moment(Date.parse(wide.at), now)}: ${wide.verdict}, census not shown`
      : context.problem;
  return {
    what: `Census (${censusLabel(census)})`,
    commit: census.commit,
    ...(context.censusBehind ? { behind: context.censusBehind } : {}),
    at: Date.parse(census.at),
    late: 2 * DAY,
    stale: 7 * DAY,
    ...(note ? { note } : {}),
  };
}

/** What each part of the full check checks of the records, as its source's label says it. */
const CHECKS = {
  core: "Core check (test262, TypeScript, bench compile)",
  wide: "Wide check (dex, bench runs)",
} as const;
/**
 * The runs that last checked the records against main: the core's (it runs on each new
 * main, so six hours is late and a day very late) and the wide steps' (a few times a
 * day: two days late, a week very late), with what came of a run that was not green.
 */
function recordsSources(context: ConformanceContext): Source[] {
  return (["core", "wide"] as const).map((part) => {
    const run = context[part];
    const [late, stale] = part === "core" ? [6 * HOUR, DAY] : [2 * DAY, 7 * DAY];
    if (!run) return { what: CHECKS[part], note: context.problem ?? "no run yet" };
    const note = run.verdict === "green" ? context.problem : outcome(run);
    return {
      what: CHECKS[part],
      commit: run.commit,
      ...(run.behind ? { behind: run.behind } : {}),
      at: Date.parse(run.at),
      late,
      stale,
      ...(note ? { note } : {}),
    };
  });
}

/** The gate steps that check each record, and the part of the full check that runs them. */
function checkedBy(
  record: "test262" | "typescript" | "benchmarks" | "benchmarkRuns" | "dex",
  backend: Backend,
): { readonly part: "core" | "wide"; readonly steps: readonly string[] } {
  if (record === "test262")
    return {
      part: "core",
      steps:
        backend === "c"
          ? ["test262-cases", "test262-builtins-cases", "test262-rest-cases"]
          : [`test262-${backend}`],
    };
  if (record === "typescript") return { part: "core", steps: [`typescript-${backend}`] };
  if (record === "benchmarks") return { part: "core", steps: ["benches"] };
  if (record === "benchmarkRuns") return { part: "wide", steps: ["bench-agree"] };
  return { part: "wide", steps: ["dex"] };
}

/**
 * What a part's last run made of a record: `pass (core)`, `FAIL (core)`, or `not run
 * (wide held)`; the run's commit and time are its source's, at the table's head.
 */
function checkedCell(
  part: "core" | "wide",
  run: CheckRun | null | undefined,
  steps: readonly string[],
): TableCell {
  if (!run) return { text: `no run yet (${part})`, color: "gray" };
  // Without its summary, a run says only which steps failed; a green one passed them all.
  const verdicts = steps.map((step) =>
    run.steps
      ? run.steps[step]
      : run.failed.includes(step)
        ? "FAIL"
        : run.verdict === "green"
          ? "PASS"
          : undefined,
  );
  if (verdicts.some((verdict) => verdict === "FAIL"))
    return { text: `FAIL (${part})`, color: "red", bold: true };
  if (verdicts.every((verdict) => verdict === "PASS"))
    return { text: `pass (${part})`, color: "green" };
  return { text: `not run (${part} ${run.verdict})`, color: "yellow" };
}

/**
 * The whole test262 suite, every case once, as the full check's last green
 * wide census counted it: each backend's directories together, then one by
 * one, by outcome, with why the refused ones did not build and why the rest
 * were not attempted; and the directories no census runs.
 */
function suiteTable(summary: ConformanceSummary, context: ConformanceContext, now: number): Table {
  const columns = [
    { key: "record", label: "test262" },
    { key: "cases", label: "cases", align: "right" as const },
    { key: "pass", label: "pass", align: "right" as const },
    { key: "fail", label: "fail", align: "right" as const },
    { key: "refused", label: "refused", align: "right" as const },
    { key: "unattempted", label: "not attempted", align: "right" as const },
    { key: "noVerdict", label: "no verdict", align: "right" as const },
    { key: "why", label: "why not run" },
  ];
  const title = "test262 suite (each case once)";
  const census = summary.census;
  if (!census)
    return {
      id: "conformance-suite",
      title,
      key: "record",
      columns,
      rows: [{ record: "no census report yet: the full check's next green wide run writes one" }],
    };
  const share = (n: number, of: number) =>
    of ? `${n} (${((100 * n) / of).toFixed(1)}%)` : String(n);
  const row = (record: string, counts: CensusTotals, why: string) => ({
    record,
    cases: counts.cases,
    pass: share(counts.outcomes.pass, counts.cases),
    fail: counts.outcomes.fail || "",
    refused: counts.outcomes.refused ? share(counts.outcomes.refused, counts.cases) : "",
    unattempted: counts.outcomes.unsupported || "",
    noVerdict: counts.outcomes["no-verdict"]
      ? {
          text: String(counts.outcomes["no-verdict"]),
          ...(counts.degraded ? { color: "yellow" as const } : {}),
        }
      : "",
    why,
  });
  const why = (counts: CensusTotals) =>
    [
      counts.outcomes.refused
        ? `refused: ${grouped(counts.refused, (family) => REFUSED[family] ?? family)}`
        : "",
      counts.outcomes.unsupported
        ? `not attempted: ${grouped(counts.notAttempted, unattempted)}`
        : "",
      counts.selected > counts.cases
        ? `${counts.selected - counts.cases} frontend negatives left to C`
        : "",
      counts.negativesAccepted ? `${counts.negativesAccepted} negatives accepted` : "",
      counts.degraded ? "a degraded run: no verdict may hold load timeouts" : "",
    ]
      .filter(Boolean)
      .join("; ");
  const rows = BACKENDS.flatMap((backend) => {
    const totals = census.backends[backend];
    if (!totals) return [];
    return [
      {
        ...row(`${NAME[backend]} all`, totals, why(totals)),
        record: { text: `${NAME[backend]} all`, bold: true },
      },
      ...Object.values(totals.slices).map((slice) =>
        row(`${NAME[backend]} ${slice.under.slice("test/".length)}`, slice, why(slice)),
      ),
    ];
  });
  for (const [directory, files] of Object.entries(census.unmeasured)) {
    rows.push({
      record: directory.slice("test/".length),
      cases: files,
      pass: "",
      fail: "",
      refused: "",
      unattempted: "",
      noVerdict: "",
      why:
        directory === "test/intl402"
          ? "ECMA-402 (Intl): no census runs it yet"
          : "no census runs it",
    });
  }
  return {
    id: "conformance-suite",
    title,
    key: "record",
    columns,
    rows,
    facts: [
      ["pass", "strict-pass (one strict variant per file; sloppy-only counted, not run)"],
      ["refused", "did not build"],
      ["not attempted", "left out by the strict lane or the harness"],
    ],
    from: [censusSource(census, context, now)],
  };
}

/**
 * The records each backend is held to, a row each: how many pass, what the rest are,
 * what is pending, and what the full check's last run that checks the record made of it
 * against main (a record's rows are rewritten as outcomes improve, so this is how
 * current it is).
 */
function conformanceTable(summary: ConformanceSummary, context: ConformanceContext): Table {
  const rows = BACKENDS.flatMap((backend) => {
    const records = summary.backends[backend];
    if (!records) return [];
    const row = (
      name: string,
      record: Parameters<typeof checkedBy>[0],
      outcomes: Readonly<Record<string, number>> | undefined,
      pending: number | undefined,
    ) => {
      const cases = total(outcomes);
      const pass = outcomes?.["pass"] ?? 0;
      const { part, steps } = checkedBy(record, backend);
      return {
        record: `${NAME[backend]} ${name}`,
        pass: cases ? `${pass} (${((100 * pass) / cases).toFixed(1)}%)` : "",
        cases,
        rest: failing(outcomes),
        pending: pending ? { text: String(pending), color: "yellow" as const } : "",
        checked: checkedCell(part, context[part], steps),
        by: `${part}: ${steps.join(", ")}`,
      };
    };
    // test262 as the cases a backend runs, so the backends compare like for like, and the frontend's negatives (C's alone) beside them.
    const test262 = (test262: NonNullable<typeof records.test262>) => {
      if (!test262.runtime || !test262.frontend)
        return [row("test262", "test262", test262.outcomes, undefined)];
      return [
        row("test262 runtime", "test262", test262.runtime.outcomes, undefined),
        ...(test262.frontend.cases
          ? [row("test262 frontend negatives", "test262", test262.frontend.outcomes, undefined)]
          : []),
      ];
    };
    return [
      ...(records.test262 ? test262(records.test262) : []),
      ...(records.typescript
        ? [row("TypeScript", "typescript", records.typescript.outcomes, records.typescript.pending)]
        : []),
      ...(records.benchmarks
        ? Object.entries(records.benchmarks.scopes).map(([scope, outcomes]) =>
            row(
              `benchmarks ${scope}`,
              "benchmarks",
              outcomes.outcomes,
              records.benchmarks?.pending,
            ),
          )
        : []),
      ...(records.benchmarkRuns
        ? [
            row(
              "benchmark runs",
              "benchmarkRuns",
              records.benchmarkRuns.outcomes,
              records.benchmarkRuns.pending,
            ),
          ]
        : []),
      ...(records.dex ? [row("dex", "dex", records.dex.outcomes, records.dex.pending)] : []),
    ];
  });
  return {
    id: "conformance",
    title: "Records (per backend; pending: written after landing)",
    key: "record",
    columns: [
      { key: "record", label: "record" },
      { key: "pass", label: "pass", align: "right" },
      { key: "cases", label: "of", align: "right" },
      { key: "pending", label: "pending", align: "right" },
      { key: "checked", label: "check" },
      { key: "rest", label: "other outcomes" },
    ],
    rows,
    from: recordsSources(context),
  };
}

/**
 * The conformance gauges: how old the census is (wide runs come a few times a day:
 * two days is late, a week very late), and when the core last checked the records
 * (it runs on each new main: six hours is late, a day very late), red when a record's
 * step failed there.
 */
export function conformanceGauges(
  summary: ConformanceSummary,
  context: ConformanceContext,
  now: number,
): Gauge[] {
  const section = "conformance";
  const gauges: Gauge[] = [];
  const census = summary.census;
  if (census) {
    const age = now - Date.parse(census.at);
    gauges.push({
      id: "census.age",
      label: "census age",
      section,
      value: Math.round((age / DAY) * 10) / 10,
      unit: "days",
      text: `${ago(age)} (${short(census.commit)})`,
      limits: { amber: 2, red: 7 },
      why: censusSource(census, context, now).note ?? censusLabel(census),
    });
  }
  const core = context.core;
  if (core) {
    const age = now - Date.parse(core.at);
    const failed = BACKENDS.flatMap((backend) =>
      (["test262", "typescript", "benchmarks"] as const).flatMap(
        (record) => checkedBy(record, backend).steps,
      ),
    ).filter((step, index, all) => all.indexOf(step) === index && core.steps?.[step] === "FAIL");
    gauges.push({
      id: "records.checked",
      label: "core records check",
      section,
      value: Math.round((age / HOUR) * 10) / 10,
      unit: "hours",
      text: `${failed.length ? `FAIL (${failed.join(", ")})` : "pass"} · ${ago(age)} ago (${short(core.commit)})`,
      limits: { amber: 6, red: 24 },
      ...(failed.length ? { state: "red" as const } : {}),
      why: "test262, TypeScript and bench compile records, on each new main",
    });
  }
  return gauges;
}

/**
 * The benchmarks page: progress across the newest complete runs first (against each
 * comparator, and what changed since the last run beyond its noise), then the newest
 * run's identity, its verdict counts, and each case with its noise and trend.
 */
export function benchmarkReport(
  summary: BenchmarksSummary,
  now = Date.now(),
  { runs, unread }: History = { runs: [], unread: [] },
  context: BenchmarksContext = {},
): Report {
  const progress = progressTable(runs);
  const changed = changesTable(runs);
  const regressions = regressionCount(runs);
  // Every table ends at the newest run: the progress and changes tables lead up to it.
  const from = newestRun(summary, context, now);
  const sourced = (table: Table): Table => (from ? { ...table, from: [from] } : table);
  return {
    tables: [
      ...(progress ? [progress] : []),
      ...(changed ? [changed] : []),
      runTable(summary, now),
      countsTable(summary),
      rowsTable(summary, runs),
    ].map(sourced),
    gauges: [
      ...benchmarkGauges(summary, now),
      ...(unread.length
        ? [
            {
              id: "bench-unread",
              label: "runs this page cannot read",
              section: "benchmarks",
              value: unread.length,
              state: "red" as const,
              why: `missing from progress and changes: ${unread
                .map((each) => `${each.name} (schema version ${each.schemaVersion})`)
                .join(", ")}; teach status/bench-history.ts (RUN_SCHEMAS) to read them`,
            },
          ]
        : []),
      ...(regressions === undefined
        ? []
        : [
            {
              id: "bench-regressions",
              label: "slower than last run (beyond noise)",
              section: "benchmarks",
              value: regressions,
              limits: { amber: 1, red: 10, worse: "higher" as const },
              why: "per case and backend, the two newest runs",
            },
          ]),
    ],
  };
}
export function conformanceReport(
  summary: ConformanceSummary,
  context: ConformanceContext = {},
  now = Date.now(),
): Report {
  return {
    tables: [suiteTable(summary, context, now), conformanceTable(summary, context)],
    gauges: conformanceGauges(summary, context, now),
  };
}
