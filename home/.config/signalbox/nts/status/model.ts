// USER DATA: NTS's presentation DTOs. These are not Signalbox SDK abstractions.
import { source } from "signalbox/core/remote";

export type Color = "red" | "green" | "yellow" | "gray" | "cyan" | "blue";
export type TableCell =
  | string
  | number
  | {
      readonly text: string;
      readonly color?: Color;
      readonly bold?: boolean;
      /** The issue the cell is about: a page may open it. */
      readonly issue?: number;
      /** A trend, oldest first (null where a run had none): the web draws it as a line;
       * the text says it in glyphs for the terminal. */
      readonly series?: readonly (number | null)[];
    };
export type TableRow = Readonly<Record<string, TableCell>>;
/** Main's commits after a commit: all of them, and those that change compiler/ or runtime/. */
export type Behind = { readonly commits: number; readonly compiler: number };
/**
 * What a table's results are of: the run behind them, at which commit and when, so a
 * page says how old what it shows is. A live table (the queue, the machine) has none:
 * it is as old as the reading.
 */
export type Source = {
  /** What measured them, as a label: "Census (last green wide run)". */
  readonly what: string;
  readonly commit?: string | null;
  readonly behind?: Behind;
  /** When it was measured (ms). */
  readonly at?: number | null;
  /** Past this age (ms) the results are late (yellow); past `stale`, very late (red). */
  readonly late?: number;
  readonly stale?: number;
  /** What else to know, compact: a newer run not shown, and why. */
  readonly note?: string;
};
export type Table = {
  readonly id: string;
  readonly title: string;
  readonly columns: readonly {
    readonly key: string;
    readonly label: string;
    readonly align?: "left" | "right";
  }[];
  readonly rows: readonly TableRow[];
  readonly key?: string;
  readonly facts?: readonly (readonly [string, string])[];
  /** Where the table's results come from; absent on a live table. */
  readonly from?: readonly Source[];
  /** A row's own table, by the row's key: what its details show (a case's runs). */
  readonly details?: Readonly<Record<string, Table>>;
};
export type Gauge = {
  readonly id: string;
  readonly label: string;
  readonly section?: string;
  readonly value: number;
  readonly unit?: string;
  readonly text?: string;
  readonly state?: "ok" | "amber" | "red";
  readonly limits?: {
    readonly amber?: number;
    readonly red?: number;
    readonly worse?: "lower" | "higher";
  };
  readonly why?: string;
};
import type { WorkClaim } from "@signalbox/kit/shared/protocol";
export type { WorkClaim };
export type Report = {
  readonly claims?: readonly WorkClaim[];
  readonly tables: readonly Table[];
  readonly gauges: readonly Gauge[];
};
export type Reading = Report & {
  readonly root: string;
  readonly readAt: number;
};
export const ntsPages = ["Benchmarks", "Conformance", "Full check", "Machine", "Landing"] as const;
export type NtsPage = (typeof ntsPages)[number];
export function isNtsPage(value: string): value is NtsPage {
  return ntsPages.some((page) => page === value);
}
export const ntsSources = {
  Benchmarks: source<Reading>("nts.benchmarks"),
  Conformance: source<Reading>("nts.conformance"),
  "Full check": source<Reading>("nts.full-check"),
  Machine: source<Reading>("nts.machine"),
  Landing: source<Reading>("nts.landing"),
} as const;
const HOUR = 3_600_000;
const DAY = 24 * HOUR;
/** A span as the pages say it: minutes, hours, then days. */
export function ago(ms: number): string {
  const span = Math.max(0, ms);
  if (span < HOUR) return `${Math.round(span / 60_000)} min`;
  if (span < 2 * DAY) return `${(span / HOUR).toFixed(span < 10 * HOUR ? 1 : 0)} h`;
  return `${(span / DAY).toFixed(1)} d`;
}
/** A moment as the pages write it: the local date and time, and how long ago. */
export function moment(at: number, now: number): string {
  const date = new Date(at);
  const two = (value: number) => String(value).padStart(2, "0");
  return `${two(date.getMonth() + 1)}-${two(date.getDate())} ${two(date.getHours())}:${two(date.getMinutes())} (${ago(now - at)} ago)`;
}
/** How far behind main a commit is: `270 behind main (48 compiler)`. */
export function behindText(behind: Behind): string {
  if (!behind.commits) return "at main";
  return `${behind.commits} behind main (${behind.compiler} compiler)`;
}
/**
 * A source as a label and its details (`0cd07c4baf18 · 563 behind main (87 compiler) ·
 * 11-27 06:18 (6.8 d ago)`), coloured by its age against its own expectation.
 */
export function sourceLine(
  source: Source,
  now: number,
): { readonly label: string; readonly detail: string; readonly color?: Color } {
  const age = source.at ? now - source.at : undefined;
  const color =
    age === undefined
      ? undefined
      : source.stale !== undefined && age > source.stale
        ? ("red" as const)
        : source.late !== undefined && age > source.late
          ? ("yellow" as const)
          : undefined;
  const detail = [
    source.commit?.slice(0, 12),
    source.behind && behindText(source.behind),
    source.at ? moment(source.at, now) : undefined,
  ]
    .filter(Boolean)
    .join(" · ");
  return { label: source.what, detail, ...(color ? { color } : {}) };
}
/** The different sources a report's tables show, in their order. */
export function sourcesOf(report: Report): Source[] {
  const seen = new Set<string>();
  return report.tables.flatMap((table) =>
    (table.from ?? []).filter((source) => {
      const key = `${source.what}\0${source.commit ?? ""}\0${source.at ?? ""}`;
      if (seen.has(key)) return false;
      seen.add(key);
      return true;
    }),
  );
}
export function cellText(cell: TableCell | undefined): string {
  return cell === undefined ? "" : typeof cell === "object" ? cell.text : String(cell);
}
/** The issue a row is about: its first cell that names one, in its table's column order. */
export function rowIssue(table: Table, row: TableRow): number | undefined {
  for (const column of table.columns) {
    const cell = row[column.key];
    if (typeof cell === "object" && cell.issue) return cell.issue;
  }
  return undefined;
}
export function gaugeState(gauge: Gauge): "ok" | "amber" | "red" {
  if (gauge.state) return gauge.state;
  const crossed = (limit: number | undefined) =>
    limit !== undefined &&
    (gauge.limits?.worse === "lower" ? gauge.value <= limit : gauge.value >= limit);
  return crossed(gauge.limits?.red) ? "red" : crossed(gauge.limits?.amber) ? "amber" : "ok";
}
export function tableRows(report: Report | undefined) {
  return (
    report?.tables.flatMap((table) =>
      table.rows.map((row, index) => ({
        id: `${table.id}/${table.key ? cellText(row[table.key]) : index}`,
        table,
        row,
      })),
    ) ?? []
  );
}
export type NtsRow = ReturnType<typeof tableRows>[number];
export function healthReport(gauges: readonly Gauge[]): Report {
  return {
    gauges,
    tables: [
      {
        id: "nts-health",
        title: "NTS health",
        key: "id",
        columns: [
          { key: "metric", label: "metric" },
          { key: "state", label: "state" },
          { key: "reading", label: "reading" },
          { key: "why", label: "context" },
        ],
        rows: gauges.map((gauge) => ({
          id: `${gauge.section}/${gauge.id}`,
          metric: `${gauge.section ?? "NTS"} · ${gauge.label}`,
          state: {
            text: gaugeState(gauge),
            color:
              gaugeState(gauge) === "red"
                ? "red"
                : gaugeState(gauge) === "amber"
                  ? "yellow"
                  : "green",
          },
          reading: gauge.text ?? `${gauge.value}${gauge.unit ? ` ${gauge.unit}` : ""}`,
          why: gauge.why ?? "",
        })),
      },
    ],
  };
}
