// NTS machine projections, ported from ~/.config/signalbox/nts/machine.ts.
import { z } from "zod";
import type { Gauge, Report, Table, TableCell, TableRow } from "./model.ts";

const GIB = 1024 ** 3;
const gib = (bytes: number) => `${(bytes / GIB).toFixed(1)} GiB`;
const gb = (bytes: number | null) => (bytes === null ? "" : `${Math.round(bytes / 1e9)} GB`);
const ago = (seconds: number) =>
  seconds < 3600
    ? `${Math.round(seconds / 60)}m`
    : seconds < 86_400
      ? `${Math.round(seconds / 3600)}h`
      : `${Math.round(seconds / 86_400)}d`;

/**
 * What `pool.ts status --json` prints (`version: 1`, or 2 from #884, which adds a held or
 * landed tree's worker presence; this application does not read it yet). Version 3
 * (#1523) is the fast default: it reads neither target sizes nor the Git status of a tree
 * whose branch or worker record already decides its state, and reports those as null
 * ("not read"); `--details` still prints the full version 2.
 */
export interface PoolStatus {
  readonly pool: string;
  readonly room: {
    readonly ok: boolean;
    readonly free_bytes: number;
    readonly floor_bytes: number;
    readonly unbuilt: number;
    readonly why: string | null;
  };
  readonly trees: readonly {
    readonly name: string;
    readonly path: string;
    readonly state: string;
    readonly task: string | null;
    readonly ahead: number;
    readonly behind: number;
    /** Version 3: null when the tree's Git status was not read. */
    readonly uncommitted: number | null;
    readonly idle_ms: number | null;
    readonly target_bytes: number | null;
    /** Version 2, held and landed trees: whether a worker is present in the tree. */
    readonly worker_presence?: "attached" | "detached" | "unknown";
    readonly detached_at?: number | null;
    readonly presence_diagnostic?: string | null;
  }[];
}

const nullable = z.number().nullable();
/**
 * What `admit.ts --status --json` prints (kind "memory", versions 3 to 5): the machine
 * line, who waits in it, in its order; the jobs it started,
 * each with what it holds now, its key's measured peak and the growth still to come it is
 * counted for; the last day's retries after the machine's OOM killer took a command; and
 * the landing's protection (version 3, nts #1357): the room every line keeps for it, read
 * from the landing slice's memory.low; `stale` when it is raised while nothing is checked.
 * Version 4 adds the raised control drop-ins of an idle landing (nts #1498), version 5
 * each started job's `borrowed` peaks: the keys whose peak came from another tree's
 * history, since a key its tree never measured is forecast from the machine's others
 * (#1473), and version 6 every `raised` protection layer in place of the drop-ins.
 *
 * nts bumps the version for any field added, removed or retyped, and most bumps only add.
 * So the version is a floor (3, the first with this shape), not a list: every field this
 * reads is checked by shape, and a change to one of them fails here by name.
 */
export const lineStatus = z.object({
  version: z.number().int().min(3),
  kind: z.literal("memory"),
  machine: z.object({ total_bytes: z.number(), available_bytes: z.number() }),
  line: z.array(
    z.object({ id: z.string(), what: z.string(), rank: z.string(), waited_s: z.number() }),
  ),
  started: z.array(
    z.object({
      id: z.string(),
      what: z.string(),
      rank: z.string(),
      since: z.string(),
      charge_bytes: nullable,
      peak_bytes: nullable,
      sampled_peak_bytes: nullable,
      to_come_bytes: z.number(),
      borrowed: z.record(z.string(), z.array(z.string())).nullable().optional(),
    }),
  ),
  oom_retries: z.array(z.unknown()),
  landing_protection: z.object({
    bytes: nullable,
    checking: z.boolean().nullable(),
    stale: z.boolean(),
    unread: z.string().nullable(),
    /** Version 6, the landing idle: each layer still holding a nonzero MemoryLow. */
    raised: z
      .array(
        z.object({ unit: z.string(), layer: z.string(), where: z.string(), value: z.string() }),
      )
      .optional(),
  }),
});
export type LineStatus = z.infer<typeof lineStatus>;
/** The status as the machine line, or an error naming what does not read as one. */
export function readLineStatus(value: unknown): LineStatus {
  const read = lineStatus.safeParse(value);
  if (!read.success)
    throw new Error(
      `NTS memory status does not read as the machine line: ${z.prettifyError(read.error)}`,
    );
  return read.data;
}

/** The waits' limits (MainClaude, 11-09): a landing kept waiting past two minutes is red, anything past fifteen amber. */
const LANDING_WAIT_S = 120;
const ANY_WAIT_S = 900;
const late = (waiter: LineStatus["line"][number]) =>
  (waiter.rank === "landing" && waiter.waited_s > LANDING_WAIT_S) || waiter.waited_s > ANY_WAIT_S;
const total = (bytes: readonly number[]) => bytes.reduce((sum, each) => sum + each, 0);

/** The layers still raised for an idle landing: `nts.slice runtime 16G`. */
function raisedText(protection: LineStatus["landing_protection"]): string {
  return (protection.raised ?? [])
    .map((layer) => `${layer.unit} ${layer.layer} ${layer.value}`)
    .join(", ");
}
/** The landing's protection, compact: `landing kept 16.4 GiB (checking)`. */
function protectionText(protection: LineStatus["landing_protection"]): string {
  if (protection.bytes === null) return "landing protection unread";
  const kept = protection.bytes ? gib(protection.bytes) : "none";
  // Version 6 names a stale raise in any layer, even one the kernel reads as zero.
  if (protection.stale) {
    const raised = raisedText(protection);
    return `landing kept ${kept} (none checking: stale${raised ? ` in ${raised}` : ""})`;
  }
  if (!protection.bytes)
    return `landing kept none${protection.checking ? " (checking, unprotected)" : ""}`;
  return `landing kept ${kept}${protection.checking ? " (checking)" : ""}`;
}
/** The machine line as a table: the jobs it started, then who waits, in its order. */
export function lineTable(status: LineStatus, nowMs: number): Table {
  const retries = status.oom_retries.length;
  return {
    id: "memory-line",
    title: `Memory: ${status.started.length} started · ${gib(total(status.started.map((job) => job.to_come_bytes)))} to come · ${status.line.length || "none"} waiting · ${protectionText(status.landing_protection)}${retries ? ` · ${retries} OOM ${retries === 1 ? "retry" : "retries"} (24 h)` : ""}`,
    key: "id",
    columns: [
      { key: "state", label: "" },
      { key: "rank", label: "rank" },
      { key: "holds", label: "holds", align: "right" },
      { key: "peak", label: "measured peak", align: "right" },
      { key: "most", label: "most so far", align: "right" },
      { key: "toCome", label: "to come", align: "right" },
      { key: "since", label: "for", align: "right" },
      { key: "what", label: "what" },
    ],
    rows: [
      ...status.started.map((job) => ({
        id: job.id,
        state: { text: "started", color: "green" as const },
        rank: job.rank,
        holds: job.charge_bytes === null ? "" : gib(job.charge_bytes),
        peak:
          job.peak_bytes === null
            ? { text: "unmeasured", color: "yellow" as const }
            : job.borrowed
              ? { text: `${gib(job.peak_bytes)} other tree`, color: "yellow" as const }
              : gib(job.peak_bytes),
        most: job.sampled_peak_bytes === null ? "" : gib(job.sampled_peak_bytes),
        toCome: gib(job.to_come_bytes),
        since: ago((nowMs - Date.parse(job.since)) / 1000),
        what: job.what,
      })),
      ...status.line.map((waiter, place) => ({
        id: waiter.id,
        state: {
          text: `waiting, ${place + 1} of ${status.line.length}`,
          color: late(waiter) ? ("red" as const) : ("yellow" as const),
        },
        rank: waiter.rank,
        holds: "",
        peak: "",
        most: "",
        toCome: "",
        since: ago(waiter.waited_s),
        what: waiter.what,
      })),
    ],
  };
}

export function machineGauges(
  line: LineStatus,
  pool: PoolStatus,
  oomKills: number | undefined,
): Gauge[] {
  const longest = (waiters: LineStatus["line"]) =>
    waiters.reduce((most, waiter) => Math.max(most, waiter.waited_s), 0);
  const landing = line.line.filter((waiter) => waiter.rank === "landing");
  const minutes = (seconds: number) => Math.round((seconds / 60) * 10) / 10;
  const freeGb = Math.round(pool.room.free_bytes / 1e9);
  const floorGb = Math.round(pool.room.floor_bytes / 1e9);
  return [
    {
      id: "memory",
      label: "memory available",
      section: "machine",
      value: Math.round((line.machine.available_bytes / GIB) * 10) / 10,
      unit: "GiB",
      why: "the machine line starts a job when the room it leaves is enough (AGENTS.md, The machine): the waits say whether memory holds anything back",
    },
    {
      id: "memory.landing-wait",
      label: "a landing waiting for memory",
      section: "machine",
      value: minutes(longest(landing)),
      unit: "minutes",
      ...(landing.length ? {} : { text: "none waits" }),
      limits: { red: LANDING_WAIT_S / 60 },
      ...(landing.length
        ? {
            why: landing.map((waiter) => `${waiter.what}: ${ago(waiter.waited_s)}`).join("; "),
          }
        : {}),
    },
    {
      id: "memory.wait",
      label: "longest wait for memory",
      section: "machine",
      value: minutes(longest(line.line)),
      unit: "minutes",
      ...(line.line.length ? {} : { text: "none waits" }),
      limits: { amber: ANY_WAIT_S / 60 },
      ...(line.line.length
        ? { why: `${line.line.length} waiting; first ${line.line[0]?.what ?? ""}` }
        : {}),
    },
    {
      id: "memory.landing-protection",
      label: "landing protection",
      section: "machine",
      value:
        line.landing_protection.bytes === null
          ? 0
          : Math.round((line.landing_protection.bytes / GIB) * 10) / 10,
      unit: "GiB",
      text: protectionText(line.landing_protection),
      // Raised with no landing checking, it keeps room from every lower rank (nts #1351).
      ...(line.landing_protection.stale
        ? {
            state: "red" as const,
            why: `raised while the landing service checks nothing: every line keeps it from lower ranks${raisedText(line.landing_protection) ? ` (${raisedText(line.landing_protection)})` : ""}`,
          }
        : line.landing_protection.bytes === null
          ? { state: "amber" as const, why: line.landing_protection.unread ?? "unread" }
          : {}),
    },
    {
      id: "disk",
      label: "disk for the pool",
      section: "machine",
      value: freeGb,
      unit: "GB",
      // Near the floor is within a quarter of it; past it, no tree can be made.
      limits: { amber: Math.round(floorGb * 1.25), red: floorGb, worse: "lower" },
      ...(pool.room.ok
        ? {}
        : { state: "red" as const, why: pool.room.why ?? "no room for another tree" }),
    },
    ...(oomKills === undefined
      ? []
      : [
          {
            id: "oom",
            label: "kills for want of memory today",
            section: "machine",
            value: oomKills,
            limits: { red: 1 },
            ...(oomKills
              ? { why: "journalctl -k -g oom-kill:constraint=CONSTRAINT_NONE shows them" }
              : {}),
          },
        ]),
  ];
}

function poolTable(status: PoolStatus): Table {
  return {
    id: "pool",
    title: `The pool: ${status.pool}`,
    key: "tree",
    columns: [
      { key: "tree", label: "tree", align: "right" },
      { key: "state", label: "state" },
      { key: "task", label: "task" },
      { key: "ahead", label: "ahead", align: "right" },
      { key: "behind", label: "behind", align: "right" },
      { key: "uncommitted", label: "uncommitted", align: "right" },
      { key: "idle", label: "idle", align: "right" },
      { key: "target", label: "target", align: "right" },
    ],
    rows: status.trees.map((tree) => ({
      tree: tree.name,
      state: {
        text: tree.state,
        color: tree.state === "free" ? "green" : tree.state === "held" ? "cyan" : "yellow",
      },
      task: tree.task ?? "",
      ahead: tree.ahead,
      behind: tree.behind,
      uncommitted:
        tree.uncommitted === null
          ? { text: "not read", color: "gray" }
          : tree.uncommitted
            ? { text: String(tree.uncommitted), color: "yellow" }
            : 0,
      idle: tree.idle_ms === null ? "" : ago(tree.idle_ms / 1000),
      target: gb(tree.target_bytes),
    })),
  };
}

const UNIT_COLUMNS = [
  { key: "unit", label: "unit" },
  { key: "state", label: "state" },
  { key: "since", label: "since", align: "right" as const },
  { key: "memory", label: "memory", align: "right" as const },
  { key: "cpu", label: "CPU time", align: "right" as const },
];

/** `systemctl show`'s blocks of properties as the units table's rows: a failed unit in red, an active one in green. */
export function unitRows(shown: string, nowMs: number): TableRow[] {
  const now = nowMs / 1000;
  return shown
    .split("\n\n")
    .map(
      (block) =>
        Object.fromEntries(
          block
            .split("\n")
            .map((line) => [line.slice(0, line.indexOf("=")), line.slice(line.indexOf("=") + 1)]),
        ) as Record<string, string>,
    )
    .filter((unit) => unit["Id"])
    .map((unit) => {
      const active = unit["ActiveState"] ?? "";
      const memory = Number(unit["MemoryCurrent"]);
      const cpu = Number(unit["CPUUsageNSec"]);
      const changed = Number(unit["StateChangeTimestamp"]?.replace(/^@/, ""));
      return {
        unit: (unit["Id"] ?? "").replace(/\.service$/, ""),
        state: {
          text: `${active} ${unit["SubState"] ?? ""}`.trim(),
          ...(active === "failed"
            ? { color: "red" as const }
            : active === "active"
              ? { color: "green" as const }
              : {}),
        },
        since: Number.isFinite(changed) && changed > 0 ? ago(now - changed) : "",
        memory: Number.isFinite(memory) ? gib(memory) : "",
        cpu: Number.isFinite(cpu) ? ago(cpu / 1e9) : "",
      };
    });
}

export interface MachineSnapshot {
  readonly pool: PoolStatus;
  readonly line: LineStatus;
  readonly units: string;
  readonly load: string;
  readonly measurementLock: TableCell;
  readonly oomKills?: number;
}
export function machineReport(snapshot: MachineSnapshot, now = Date.now()): Report {
  const { pool, line } = snapshot;
  const machine: Table = {
    id: "machine",
    title: "The machine",
    columns: [
      { key: "what", label: "" },
      { key: "state", label: "" },
    ],
    rows: [
      {
        what: "memory",
        state: {
          text: `${gib(line.machine.available_bytes)} available of ${gib(line.machine.total_bytes)}${line.line.length ? `; ${line.line.length} waiting for it` : ""}`,
          // Memory is short when work waits for it: red when a wait is past its limit.
          color: line.line.some(late) ? "red" : line.line.length ? "yellow" : "green",
        },
      },
      { what: "CPUs 4-5", state: snapshot.measurementLock },
      {
        what: "disk",
        state: {
          text: pool.room.ok
            ? `room for another tree: ${gb(pool.room.free_bytes)} free, ${gb(pool.room.floor_bytes)} needed`
            : (pool.room.why ?? "no room for another tree"),
          color: pool.room.ok ? "green" : "red",
        },
      },
      { what: "load", state: snapshot.load },
    ],
  };
  return {
    claims: pool.trees.flatMap((tree) => {
      const issue = tree.state === "held" ? /^(\d+)(?:-|$)/.exec(tree.task ?? "")?.[1] : undefined;
      if (!issue) return [];
      return [
        {
          issue: Number(issue),
          what: `tree ${tree.name}${tree.ahead ? ` · ${tree.ahead} unlanded` : ""}`,
          path: tree.path,
          ...(tree.idle_ms === null ? {} : { idleMs: tree.idle_ms }),
        },
      ];
    }),
    tables: [
      machine,
      lineTable(line, now),
      {
        id: "units",
        title: "NTS services",
        key: "unit",
        columns: UNIT_COLUMNS,
        rows: unitRows(snapshot.units, now),
      },
      poolTable(pool),
    ],
    gauges: machineGauges(line, pool, snapshot.oomKills),
  };
}
