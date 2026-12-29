// The quick check of a commit its worker reports ready: scripts/quick.sh in the task's
// tree, the repository's own cheap checks, 15 to 20 s. The landing runs them too; here a
// failure comes back before anyone reads the change or it waits in the queue.
import { execFile } from "node:child_process";
import { dirname } from "node:path";
import { fileURLToPath } from "node:url";
import type { CheckResult } from "@signalbox/kit/orchestration/task-parts";
import { pinnedNode } from "../status/commands.ts";

const SCRIPT = fileURLToPath(new URL("../scripts/quick.sh", import.meta.url));

/** timeout's exit codes when it stopped the script at its bound (KILL: it ignored TERM). */
const TIMED_OUT = [124, 137];

/**
 * Passes or fails a commit; what stops the check from running at all is an error, never a
 * failure of the commit. `timeout` bounds the script and ends every process it started,
 * at the bound and when the host stops the check (`signal`).
 */
export async function ntsQuickCheck(
  tree: string,
  commit: string,
  signal: AbortSignal,
  seconds = 300,
): Promise<CheckResult> {
  // The tree's own Node leads PATH: the host runs on another.
  const node = await pinnedNode(tree);
  return new Promise((resolve, reject) =>
    execFile(
      "timeout",
      ["--kill-after=10", String(seconds), "bash", SCRIPT, commit],
      {
        cwd: tree,
        env: { ...process.env, PATH: `${dirname(node)}:${process.env.PATH ?? ""}` },
        maxBuffer: 16 * 1024 * 1024,
        signal,
      },
      (error, stdout, stderr) => {
        const output = `${stdout}${stderr}`.trim();
        const code = error?.code;
        if (!error) resolve({ ok: true, output });
        else if (signal.aborted) reject(error);
        else if (code === 1 || code === 2) resolve({ ok: false, output });
        else if (typeof code === "number" && TIMED_OUT.includes(code))
          resolve({
            ok: false,
            output: `${output}\nThe quick checks did not finish within ${seconds} s and were stopped. If your change is not the cause, the machine was busy: report the same commit again.`,
          });
        else reject(new Error(`quick.sh in ${tree}: ${output || error.message}`));
      },
    ),
  );
}
