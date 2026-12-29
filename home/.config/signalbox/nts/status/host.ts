// The NTS dashboard's pages as JSON sources. Landing and Full check project the
// statuses the orchestration already keeps current; the other pages read their
// own NTS commands, and only while someone views them, each part as often as it
// changes and costs.
import { resolve } from "node:path";
import { z } from "zod";
import { combineReadables, mapReadable, polledSource } from "signalbox/core";
import type { Capability, Extension, Readable } from "signalbox/core";
import { expandPath } from "signalbox/core/utils";
import { exposeSource } from "signalbox/host";
import { ntsSources } from "./model.ts";
import type { NtsPage, Reading, Report } from "./model.ts";
import { intervals, liveReaders } from "./readers.ts";
import type { MachineNow, MachineSlow } from "./readers.ts";
import { machineReport } from "./machine.ts";
import { fullCheckReport } from "./full-check.ts";
import type { FullCheckStatus } from "./full-check.ts";
import { landingReport } from "./landing.ts";
import type { LandingStatus } from "./landing.ts";

export function ntsObservations(options: {
  readonly root: string;
  readonly landing: Capability<Readable<LandingStatus>>;
  readonly fullCheck: Capability<Readable<FullCheckStatus>>;
}): Extension {
  const root = resolve(expandPath(options.root));
  const reading = (report: Report, readAt: number): Reading => ({ ...report, root, readAt });
  const page = <T>(
    name: NtsPage,
    source: Capability<Readable<T>>,
    project: (value: T, at: number) => Reading,
  ) =>
    exposeSource({
      ref: ntsSources[name],
      requires: [source],
      output: z.custom<Reading>(),
      resolve: (context) => mapReadable(context.get(source), project),
    });
  /** A part read every `interval` while someone views a page that shows it. */
  const polled = <T>(
    id: string,
    interval: number,
    read: (readers: ReturnType<typeof liveReaders>) => Promise<T>,
  ) =>
    polledSource<{ value: T; readAt: number }>({
      id: `nts-observations/${id}`,
      interval,
      demand: "subscribed",
      read: async (signal) => ({
        value: await read(liveReaders(root, signal)),
        readAt: Date.now(),
      }),
    });
  const benchmarks = polled("Benchmarks", intervals.Benchmarks, (read) => read.Benchmarks());
  const conformance = polled("Conformance", intervals.Conformance, (read) => read.Conformance());
  // The Machine page in two parts, each read as often as it changes and costs: what the
  // pool and the kernel log say is read each minute, the rest every 15 s.
  const machine = polled<MachineNow>("Machine", intervals.machine, (read) => read.machine());
  const machineSlow = polled<MachineSlow>("Machine/slow", intervals.machineSlow, (read) =>
    read.machineSlow(),
  );
  return {
    id: "nts-dashboard",
    extensions: [
      ...[benchmarks, conformance, machine, machineSlow].map((part) => part.extension),
      page("Benchmarks", benchmarks.key, ({ value, readAt }) => reading(value, readAt)),
      page("Conformance", conformance.key, ({ value, readAt }) => reading(value, readAt)),
      exposeSource({
        ref: ntsSources.Machine,
        requires: [machine.key, machineSlow.key],
        output: z.custom<Reading>(),
        resolve: (context) =>
          combineReadables([context.get(machine.key), context.get(machineSlow.key)], (now, slow) =>
            // The page is as old as its older part; the ages in it are the newer part's.
            reading(
              machineReport({ ...now.value, ...slow.value }, now.readAt),
              Math.min(now.readAt, slow.readAt),
            ),
          ),
      }),
      page("Landing", options.landing, (status, at) => reading(landingReport(status), at)),
      page("Full check", options.fullCheck, (status, at) => reading(fullCheckReport(status), at)),
    ],
  };
}
