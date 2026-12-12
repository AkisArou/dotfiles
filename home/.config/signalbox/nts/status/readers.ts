// USER READERS: only NTS status commands. No benchmarks, builds or services are started.
import { execFile } from "node:child_process";
import { promisify } from "node:util";
import { readFile, stat } from "node:fs/promises";
import { benchmarkReport, conformanceReport } from "./records.ts";
import { benchmarkHistory } from "./bench-history.ts";
import type { BenchmarksSummary, CheckRun, ConformanceSummary } from "./records.ts";
import { machineReport, readLineStatus } from "./machine.ts";
import { fullCheckStatus, pinnedNode, poolStatus } from "./commands.ts";
import type { FullCheckStatus } from "./full-check.ts";
import type { Behind, NtsPage, Report, TableCell } from "./model.ts";
import { checked } from "./status.ts";

const execute = promisify(execFile);
/** Pages read on their own; Landing and Full check project the orchestration's sources. */
export type ReadPage = Exclude<NtsPage, "Landing" | "Full check">;
const intervals: Record<ReadPage, number> = {
  Benchmarks: 300_000,
  Conformance: 300_000,
  Machine: 15_000,
};
export { intervals };
export function liveReaders(
  root: string,
  signal: AbortSignal,
): Record<ReadPage, () => Promise<Report>> {
  async function run(command: string, args: readonly string[], timeout = 30_000) {
    const result = await execute(command, [...args], {
      cwd: root,
      signal,
      timeout,
      maxBuffer: 16 * 1024 * 1024,
    });
    return result.stdout;
  }
  const json = async (args: readonly string[]) =>
    JSON.parse(await run(await pinnedNode(root), args, 60_000)) as unknown;
  /** Main's commits after `commit`: all of them, and those to compiler/ or runtime/. */
  async function behindMain(commit: string): Promise<Behind> {
    if (!/^[a-f0-9]{7,64}$/i.test(commit)) throw new Error(`Invalid NTS record commit: ${commit}`);
    const count = async (...paths: string[]) => {
      const args = ["--no-optional-locks", "rev-list", "--count", `${commit}..main`];
      const counted = Number(
        (await run("git", paths.length ? [...args, "--", ...paths] : args)).trim(),
      );
      if (!Number.isSafeInteger(counted) || counted < 0)
        throw new Error(`Invalid commit count for ${commit}`);
      return counted;
    };
    return { commits: await count(), compiler: await count("compiler", "runtime") };
  }
  /**
   * The full check's status, which says how current the records and runs these pages
   * show are. Unreadable, the pages still show their numbers and say why they cannot
   * say more.
   */
  async function fullCheck(): Promise<
    { readonly status: FullCheckStatus } | { readonly problem: string }
  > {
    try {
      return { status: await fullCheckStatus(root, signal) };
    } catch (error) {
      signal.throwIfAborted();
      return { problem: `full check status unreadable (${(error as Error).message})` };
    }
  }
  /** A part's last run as the records' check: its verdict, and each step's from its summary. */
  async function checkRun(record: FullCheckStatus["core"]["last_run"]): Promise<CheckRun | null> {
    if (!record) return null;
    let steps: Record<string, string> | undefined;
    try {
      steps = Object.fromEntries(
        (await readFile(`${record.run}/summary.tsv`, "utf8"))
          .split("\n")
          .slice(1)
          .filter(Boolean)
          .map((line) => line.split("\t").slice(0, 2) as [string, string]),
      );
    } catch (error) {
      // A run that kept no summary says only which steps failed.
      if ((error as NodeJS.ErrnoException).code !== "ENOENT") throw error;
    }
    return {
      commit: record.commit,
      at: record.at,
      verdict: record.verdict,
      failed: record.failed,
      ...(record.reason ? { reason: record.reason } : {}),
      behind: await behindMain(record.commit),
      ...(steps ? { steps } : {}),
    };
  }
  return {
    async Benchmarks() {
      const summary = checked<BenchmarksSummary>(
        await json(["tooling/records/summary.ts", "benchmarks"]),
        "benchmarks",
        // Version 2 added fields this projection does not read (references, ownBest);
        // version 3 adds each row's kind (launch, peak-rss: ratios of bytes) and cells' peakRss;
        // version 4 adds executable-size rows (ratios of shipped file bytes) and their sizes;
        // version 5 adds own-best timing changes and requires them for a timed slowerThanBest
        // (ownBest, which this projection does not read).
        [2, 3, 4, 5],
        "benchmarks",
      );
      const full = await fullCheck();
      return benchmarkReport(
        summary,
        Date.now(),
        // Progress across the newest complete runs (each run file read once).
        await benchmarkHistory(root),
        {
          ...(summary.run ? { behind: await behindMain(summary.run.compiler.commit) } : {}),
          ...("status" in full ? { night: full.status.benchmarks.last } : full),
        },
      );
    },
    async Conformance() {
      const summary = checked<ConformanceSummary>(
        await json(["tooling/records/summary.ts", "conformance"]),
        "conformance",
        [1],
        "conformance",
      );
      const full = await fullCheck();
      return conformanceReport(
        summary,
        {
          ...(summary.census ? { censusBehind: await behindMain(summary.census.commit) } : {}),
          ...("status" in full
            ? {
                core: await checkRun(full.status.core.last_run),
                wide: await checkRun(full.status.wide.last_run),
              }
            : full),
        },
        Date.now(),
      );
    },
    async Machine() {
      const pool = await poolStatus(root, signal);
      // Version 3 is the machine line (nts #1324) with the landing's protection (#1357);
      // 4 and 5 add fields this reads only in part (machine.ts). Its fields are read by
      // shape too, so a change that keeps the version fails by name rather than reading as empty.
      const line = readLineStatus(
        checked<unknown>(
          await json(["tooling/gate/admit.ts", "--status", "--json"]),
          "memory",
          [3, 4, 5],
          "memory",
        ),
      );
      const listed = await run(
        "systemctl",
        ["--user", "list-units", "nts-*", "--type=service", "--all", "--no-legend", "--plain"],
        10_000,
      );
      const units = [
        ...new Set([
          "nts-landing-check.service",
          "nts-full-check.service",
          ...listed
            .split("\n")
            .map((line) => line.trim().split(/\s+/)[0] ?? "")
            .filter((unit) => unit.endsWith(".service")),
        ]),
      ];
      const properties = await run(
        "systemctl",
        [
          "--user",
          "show",
          "--timestamp=unix",
          "-p",
          "Id,ActiveState,SubState,MemoryCurrent,CPUUsageNSec,StateChangeTimestamp",
          ...units,
        ],
        10_000,
      );
      let oomKills: number | undefined;
      try {
        const log = await run(
          "journalctl",
          [
            "-k",
            "--since",
            "-24h",
            "-q",
            "--no-pager",
            "-g",
            "oom-kill:constraint=CONSTRAINT_NONE",
          ],
          10_000,
        );
        oomKills = log.split("\n").filter((line) => line.includes("oom-kill:")).length;
      } catch (error) {
        signal.throwIfAborted();
        const failure = error as { code?: unknown; stderr?: string };
        if (failure.code === 1 && !failure.stderr?.trim()) oomKills = 0;
      }
      return machineReport({
        pool,
        line,
        units: properties,
        oomKills,
        load: (await readFile("/proc/loadavg", "utf8")).split(" ").slice(0, 3).join(" "),
        measurementLock: await measurementLock(),
      });
    },
  };
}

async function measurementLock(): Promise<TableCell> {
  const path = process.env.NTS_MEASUREMENT_LOCK ?? "/tmp/nts-gate/gate.lock.d";
  let pid: string;
  try {
    pid = (await readFile(`${path}/pid`, "utf8")).trim();
  } catch (error) {
    if ((error as NodeJS.ErrnoException).code !== "ENOENT") throw error;
    const exists = await stat(path).then(
      () => true,
      () => false,
    );
    return {
      text: exists ? "being taken; no pid yet" : "free",
      color: exists ? "yellow" : "green",
    };
  }
  if (!/^\d+$/.test(pid)) return { text: "measurement lock has an invalid pid", color: "yellow" };
  try {
    const command = (await readFile(`/proc/${pid}/cmdline`, "utf8"))
      .split("\0")
      .filter(Boolean)
      .join(" ");
    return { text: `held by ${pid}: ${command}`, color: "yellow" };
  } catch (error) {
    if ((error as NodeJS.ErrnoException).code !== "ENOENT") throw error;
    return { text: `stale lock: pid ${pid} is gone`, color: "red" };
  }
}
