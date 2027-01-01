// This is the NTS application's configuration. Signalbox contains no NTS policy.
import { readFileSync } from "node:fs";
import { resolve } from "node:path";
import { fileURLToPath } from "node:url";
import { projectStateDirectory } from "@signalbox/kit/host/state-directory";
import { expandPath } from "signalbox/core/utils";
import type { AgentEnvironment } from "@signalbox/kit/orchestration/agents";
import { agentEnvironment } from "./host/agent-environment.ts";
import type { OrchestrationSettings } from "./orchestration/index.ts";
import type { AttachedTerminal, TerminalProgram } from "@signalbox/kit/host/terminals";

/** The project's identity, shared with sbn: its roots, ports and coordinator choice. */
const project = JSON.parse(readFileSync(new URL("./project.json", import.meta.url), "utf8")) as {
  name: string;
  /** How it names itself to people (the console's header). */
  title: string;
  roots: string[];
  apiPort: number;
  coordinator: boolean;
  /** Where this project's state lives, when not the per-root default. Agents' tmux
   * sessions and execution receipts are tied to it, so it moves only while no agent runs. */
  state?: string;
  /** The Codex account agents use, by its home folder (CODEX_HOME), when not the user's
   * default. Read when the host starts; a session keeps the one it started with. */
  codexHome?: string;
  /** The context size, in tokens, at which Codex agents compact their conversation
   * (model_auto_compact_token_limit), when not Codex's default near the model's window. Read
   * when the host starts; a session keeps the one it started with. */
  codexCompactTokens?: number;
};
const path = (value: string) => resolve(expandPath(value));
const root = path(process.env.NTS_ROOT ?? project.roots[0]!);
export interface NtsConfig {
  /** The project's name (project.json): where its records sit, and what it is called. */
  readonly name: string;
  /** How it names itself to people (project.json). */
  readonly title: string;
  readonly root: string;
  readonly repo: string;
  /** The folders pool trees live in: every root after the checkout. */
  readonly poolRoots: readonly string[];
  readonly plan: string;
  readonly issueIntervalMs: number;
  readonly state: string;
  readonly apiPort: number;
  readonly terminalPrograms: readonly TerminalProgram[];
  readonly discoverTerminals: boolean;
  readonly orchestration: OrchestrationSettings;
  /** How the agents' environment differs from the host's: each tree's own node (host/agent-environment.ts). */
  readonly agentEnvironment: AgentEnvironment;
  readonly attachedTerminals: readonly AttachedTerminal[];
}
export const ntsConfig: NtsConfig = {
  name: project.name,
  title: project.title,
  root,
  repo: process.env.NTS_GITHUB_REPO ?? "AkisArou/nts",
  poolRoots: (process.env.NTS_POOL_ROOT ? [process.env.NTS_POOL_ROOT] : project.roots.slice(1)).map(
    path,
  ),
  plan: "docs/plan.md",
  issueIntervalMs: 120_000,
  // One state directory per project root, under XDG_STATE_HOME.
  state: projectStateDirectory({
    project: project.name,
    projectRoot: root,
    override: process.env.SIGNALBOX_NTS_STATE ?? project.state,
  }),
  apiPort: Number(process.env.SIGNALBOX_NTS_API_PORT ?? project.apiPort),
  // Native CLI flags belong here; launch is always an explicit user action.
  terminalPrograms: [
    { id: "codex", label: "Codex", command: "codex", args: [] },
    { id: "claude", label: "Claude Code", command: "claude", args: [] },
    { id: "shell", label: "Shell", command: process.env.SHELL ?? "/bin/sh", args: [] },
  ],
  // Existing Codex/Claude panes in the default tmux server under these roots
  // are discovered read-only. This never starts, stops, or adopts the agents.
  discoverTerminals: true,
  // Use tmuxTerminal({target, pane, server}) for nondefault tmux servers,
  // or supply any other TerminalTarget. Targets stay on the host.
  attachedTerminals: [],
  orchestration: {
    // project.json decides; SIGNALBOX_NTS_COORDINATOR=0 or 1 overrides it for one host.
    coordinator:
      process.env.SIGNALBOX_NTS_COORDINATOR === undefined
        ? project.coordinator
        : process.env.SIGNALBOX_NTS_COORDINATOR === "1",
    // Worker slots, rounds and each role's models: settings.json is their only
    // source. Edit it by hand or from the TUI, web view or sbn; the host applies it live.
    file: fileURLToPath(new URL("./settings.json", import.meta.url)),
  },
  agentEnvironment: agentEnvironment(
    project.codexHome ? { ...process.env, CODEX_HOME: path(project.codexHome) } : process.env,
    undefined,
    project.codexCompactTokens === undefined ? {} : { compactTokens: project.codexCompactTokens },
  ),
};
