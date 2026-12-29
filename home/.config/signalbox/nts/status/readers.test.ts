import { test } from "node:test";
import assert from "node:assert/strict";
import { mkdtemp, mkdir, writeFile, readFile, rm } from "node:fs/promises";
import { join } from "node:path";
import { tmpdir } from "node:os";
import { execFileSync } from "node:child_process";
import { liveReaders } from "./readers.ts";

test("live NTS readers execute status commands, reject changed formats and support cancellation", async () => {
  const root = await mkdtemp(join(tmpdir(), "signalbox-nts-readers-"));
  try {
    await mkdir(join(root, "tooling/records"), { recursive: true });
    const fixture = { version: 2, kind: "benchmarks", run: null, counts: null, rows: [] };
    await writeFile(join(root, "benchmarks.json"), JSON.stringify(fixture));
    await writeFile(
      join(root, "conformance.json"),
      JSON.stringify({ version: 1, kind: "conformance", backends: { c: {}, llvm: {}, jvm: {} } }),
    );
    await writeFile(
      join(root, "tooling/records/summary.ts"),
      `import {readFileSync,appendFileSync} from 'node:fs'; const kind=process.argv[2]; appendFileSync('commands.jsonl',JSON.stringify(process.argv.slice(2))+'\\n'); console.log(readFileSync(kind+'.json','utf8'));`,
    );
    // The full check's status, which says how current the records are: no runs yet.
    const part = { last_run: null, last_green: null, records: { listed: null, last: null } };
    await mkdir(join(root, "tooling/full-check"), { recursive: true });
    await writeFile(
      join(root, "tooling/full-check/service.ts"),
      `console.log(${JSON.stringify(
        JSON.stringify({
          version: 2,
          kind: "full-check",
          controller: { running: true },
          now: null,
          main: null,
          verified: { commit: null, pushed: null },
          behind: null,
          core: part,
          wide: { ...part, slot: null },
          culprits: [],
          benchmarks: { last: null, slower: [], due: null },
          count: null,
          tasks: [],
        }),
      )})`,
    );
    // The records a summary reads are committed: it is read again when HEAD moves.
    const git = (...args: string[]) =>
      execFileSync("git", ["-c", "user.name=t", "-c", "user.email=t@t", ...args], { cwd: root });
    git("init", "-q");
    const commit = () => {
      git("add", "-A");
      git("commit", "-qm", "records");
    };
    commit();
    const abort = new AbortController(),
      readers = liveReaders(root, abort.signal);
    assert.ok((await readers.Benchmarks()).tables.some((table) => table.id === "bench-run"));
    const records = (await readers.Conformance()).tables.find(
      (table) => table.id === "conformance",
    );
    assert.equal(records?.from?.[0]?.note, "no run yet");
    // Unreadable, the full check's status is said beside the records, which still show.
    await rm(join(root, "tooling/full-check/service.ts"));
    assert.match(
      (await readers.Conformance()).tables.find((table) => table.id === "conformance")?.from?.[0]
        ?.note ?? "",
      /^full check status unreadable \(/,
    );
    assert.deepEqual(
      (await readFile(join(root, "commands.jsonl"), "utf8"))
        .trim()
        .split("\n")
        .map((line) => JSON.parse(line)),
      [["benchmarks"], ["conformance"]],
      "a summary is not read again while HEAD stays",
    );
    await writeFile(join(root, "benchmarks.json"), JSON.stringify({ ...fixture, version: 999 }));
    commit();
    await assert.rejects(readers.Benchmarks(), /unsupported/);
    abort.abort();
    await assert.rejects(readers.Benchmarks(), (error) => (error as Error).name === "AbortError");
  } finally {
    await rm(root, { recursive: true, force: true });
  }
});
