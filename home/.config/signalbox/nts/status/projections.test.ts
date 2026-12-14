import { test } from "node:test";
import assert from "node:assert/strict";
import { sampleReports } from "./tests/fixtures.ts";
import { cellText, gaugeState, tableRows } from "./model.ts";
import { conformanceReport } from "./records.ts";
import { readFullCheck } from "./full-check.ts";

test("NTS benchmark and census projections preserve comparators, coverage, ratios and record ages", () => {
  const reports = sampleReports(Date.parse("2026-11-16T10:00:00Z"));
  const benchmarks = reports.Benchmarks;
  const ratios = benchmarks.tables.find((table) => table.id === "bench-rows")!;
  assert.equal(ratios.rows[0]?.case, "cyclic-churn");
  assert.equal(cellText(ratios.rows[0]?.c), "1.80");
  assert.equal(typeof ratios.rows[0]?.c === "object" && ratios.rows[0].c.color, "red");
  const comparisons = benchmarks.tables.find((table) => table.id === "bench-counts")!;
  assert.equal(comparisons.rows.length, 12);
  assert.ok(comparisons.rows.some((row) => row.backend === "LLVM" && row.versus === "Bun AOT"));
  const conformance = reports.Conformance;
  const suite = conformance.tables.find((table) => table.id === "conformance-suite")!;
  assert.ok(
    suite.rows.some(
      (row) => cellText(row.record) === "intl402" && cellText(row.why).includes("no census"),
    ),
  );
  assert.match(cellText(suite.rows[0]?.why), /sloppy-only/);
  assert.match(cellText(suite.rows[0]?.noVerdict), /5/);
  assert.ok(
    conformance.tables
      .find((table) => table.id === "conformance")!
      .rows.some((row) => cellText(row.record) === "C test262 frontend negatives"),
  );
  // Each record says what the full check's last run that checks it made of it; the
  // runs' commits and times head the table.
  const records = conformance.tables.find((table) => table.id === "conformance")!;
  const checked = (record: string) =>
    cellText(records.rows.find((row) => cellText(row.record) === record)?.checked);
  assert.equal(checked("C test262 runtime"), "pass (core)");
  assert.equal(checked("JVM TypeScript"), "FAIL (core)");
  assert.equal(checked("JVM test262 runtime"), "not run (core red)");
  assert.equal(checked("JVM dex"), "pass (wide)");
  assert.deepEqual(
    records.from?.map((source) => [source.what.split(" ")[0], source.note]),
    [
      ["Core", "red (typescript-jvm)"],
      ["Wide", "red (integrity)"],
    ],
  );
  assert.equal(
    conformance.gauges.find((gauge) => gauge.id === "records.checked")?.state,
    "red",
    "a record's failed step reds the records' gauge",
  );
  for (const report of Object.values(reports))
    assert.equal(
      new Set(tableRows(report).map((row) => row.id)).size,
      tableRows(report).length,
      "row identity must remain unique across all tables",
    );
});
test("NTS health retains project thresholds, unknown ages, and unsupported format errors", () => {
  const reports = sampleReports();
  assert.equal(
    gaugeState(reports["Full check"].gauges.find((gauge) => gauge.id === "controller")!),
    "red",
  );
  assert.equal(
    gaugeState(reports.Machine.gauges.find((gauge) => gauge.id === "memory.landing-wait")!),
    "red",
  );
  const report = conformanceReport(
    {
      backends: {
        c: { test262: { slices: { language: { under: "test/language", commit: "unknown" } } } },
        llvm: {},
        jvm: {},
      },
    },
    { problem: "full check status unreadable (no such file)" },
  );
  assert.deepEqual(report.gauges, []);
  const records = report.tables.find((table) => table.id === "conformance")!;
  assert.equal(cellText(records.rows[0]?.checked), "no run yet (core)");
  assert.match(records.from?.[0]?.note ?? "", /unreadable \(no such file\)/);
  assert.throws(() => readFullCheck({ version: 3, kind: "full-check" }), /unsupported/);
  assert.throws(
    () => readFullCheck({ version: 1, kind: "full-check", core: {} }),
    /per-part records/,
  );
});

test("the Machine page reads the machine line: started jobs, then who waits, the landing's protection; later versions read by shape; versions 1 and 2 and the old ledger fail by name", async () => {
  const { readLineStatus } = await import("./machine.ts");
  const memory = sampleReports().Machine.tables.find((table) => table.id === "memory-line")!;
  assert.deepEqual(
    memory.rows.map((row) => [cellText(row.state), cellText(row.rank), cellText(row.peak)]),
    [
      ["started", "agent", "unmeasured"],
      // A peak forecast from another tree's history (version 5) says so.
      ["started", "agent", "6.0 GiB other tree"],
      ["waiting, 1 of 1", "landing", ""],
    ],
  );
  assert.match(
    memory.title ?? "",
    /2 started · 6\.0 GiB to come · 1 waiting · landing kept 4\.0 GiB \(none checking: stale\)/,
  );
  const protection = sampleReports().Machine.gauges.find(
    (gauge) => gauge.id === "memory.landing-protection",
  )!;
  assert.equal(gaugeState(protection), "red", "a protection raised with nothing checking is red");
  // A later version that only adds fields reads; a stale raise names its layers.
  const v6 = readLineStatus({
    version: 6,
    kind: "memory",
    machine: { total_bytes: 1, available_bytes: 1 },
    line: [],
    started: [],
    oom_retries: [],
    landing_protection: {
      bytes: 0,
      checking: false,
      stale: true,
      unread: null,
      raised: [{ unit: "nts.slice", layer: "runtime", where: "/run/x.conf", value: "16G" }],
      last_wake: { at: "2026-12-13T06:00:00Z" },
    },
    holders: { unavailable: "sample" },
  });
  const { lineTable } = await import("./machine.ts");
  assert.match(
    lineTable(v6, 0).title ?? "",
    /landing kept none \(none checking: stale in nts\.slice runtime 16G\)/,
  );
  const line = { kind: "memory", machine: { total_bytes: 1, available_bytes: 1 } };
  for (const version of [1, 2])
    assert.throws(
      () => readLineStatus({ ...line, version, line: [], started: [], oom_retries: [] }),
      /does not read as the machine line/,
    );
  assert.throws(
    () =>
      readLineStatus({
        version: 1,
        kind: "memory",
        ledger: "memory.json",
        machine: { total_bytes: 1, available_bytes: 1, floor_bytes: 1 },
        admitted: [],
        waiting: [],
      }),
    /does not read as the machine line/,
  );
});

test("the pool table says a count the fast pool status did not read is not read, not zero", () => {
  const pool = sampleReports().Machine.tables.find((table) => table.id === "pool")!;
  assert.deepEqual(
    pool.rows.map((row) => [cellText(row.tree), cellText(row.uncommitted), cellText(row.target)]),
    [
      ["1", "not read", ""],
      ["2", "0", "2 GB"],
    ],
  );
});

test("a landing answer says when it ran: start to end, with the date only when not today", async () => {
  const { ranAt } = await import("../status/landing.ts");
  const end = new Date(2026, 10, 17, 10, 42).getTime();
  assert.equal(ranAt({ at: new Date(end).toISOString(), wall_s: 660 }, end), "10:31–10:42");
  assert.equal(
    ranAt({ at: new Date(end).toISOString(), wall_s: 660 }, end + 86_400_000),
    "11-17 10:31–10:42",
  );
  assert.equal(ranAt({ at: new Date(end).toISOString(), wall_s: null }, end), "10:42");
  assert.equal(ranAt({ at: "not a time", wall_s: 1 }, end), "");
});

test("the landing page lists its recent answers, the most recent first", async () => {
  const { newestFirst } = await import("./landing.ts");
  const answers = [
    { id: "a", at: "2026-11-17T14:00:00Z" },
    { id: "b", at: "2026-11-17T16:30:00Z" },
    { id: "c", at: "2026-11-17T09:15:00Z" },
  ];
  assert.deepEqual(
    newestFirst(answers).map((answer) => answer.id),
    ["b", "a", "c"],
  );
  assert.deepEqual(
    answers.map((answer) => answer.id),
    ["a", "b", "c"],
    "the input is left as it was",
  );
});

test("a landing change names its issue, so a page can open it", async () => {
  const { changeCell } = await import("./landing.ts");
  assert.deepEqual(changeCell({ issue: 824, branch: "824", sha: "126ef371a9cc0000" }), {
    text: "#824 824",
    issue: 824,
  });
  assert.equal(changeCell({ issue: null, branch: null, sha: "1f1c6d675717aaaa" }), "1f1c6d675717");
});

test("each page says where its results come from: the commit, how far behind main, when, and what was not shown", async () => {
  const { sourceLine, sourcesOf, moment } = await import("./model.ts");
  const now = Date.parse("2026-12-04T10:00:00Z");
  const reports = sampleReports(now);
  const [newest] = sourcesOf(reports.Benchmarks);
  assert.equal(
    sourcesOf(reports.Benchmarks).length,
    1,
    "every benchmark table is of the newest run",
  );
  assert.deepEqual(sourceLine(newest!, now), {
    label: "Benchmark run (newest complete)",
    detail: `${"a".repeat(12)} · 6 behind main (2 compiler) · ${moment(now - 2 * 3_600_000, now)}`,
  });
  assert.match(moment(now - 2 * 3_600_000, now), /^\d\d-\d\d \d\d:\d\d \(2\.0 h ago\)$/);
  assert.match(
    newest!.note ?? "",
    /^Night \d\d-\d\d \d\d:\d\d \(1\.0 h ago\): no run \(nts-bench exited 1/,
  );
  const [census, records, wide] = sourcesOf(reports.Conformance);
  assert.equal(census!.what, "Census (last green wide run)");
  assert.match(census!.note ?? "", /^Newer wide run b{12} .*: red, census not shown$/);
  // From nts #1592 the census can come from a red wide run whose census passed: it says so.
  const red = sampleReports(now, { censusVerdict: "red" });
  assert.equal(
    sourcesOf(red.Conformance)[0]!.what,
    "Census (newest wide run with a passing census, the run red)",
  );
  assert.match(records!.what, /^Core check/);
  assert.match(wide!.what, /^Wide check/);
  assert.equal(sourceLine(records!, now).color, undefined, "three hours is not late for the core");
  assert.equal(sourceLine({ ...records!, at: now - 30 * 3_600_000 }, now).color, "red");
  assert.equal(sourceLine({ ...records!, at: now - 8 * 3_600_000 }, now).color, "yellow");
  assert.deepEqual(sourcesOf(reports.Machine), [], "the machine is live");
  assert.deepEqual(sourcesOf(reports.Landing), [], "the queue is live");
});
