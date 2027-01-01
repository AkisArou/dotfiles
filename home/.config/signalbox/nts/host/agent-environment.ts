// The environment nts's agents run in: the host's, without what asdf's exec of the
// host's own node put there, and without the user's MCP servers and plugins.
//
// The host starts through asdf's node shim, whose exec puts that node's install (and its
// plugin's shims) ahead of ~/.asdf/shims and sets ASDF_INSTALL_*. Inherited, those would
// pin every agent to the host's node; nts pins its node per tree (.tool-versions), which
// ~/.asdf/shims resolves by directory.
//
// The user's global Codex and Claude Code configuration serves their other projects. Its
// MCP servers cost every Codex session about 0.9 GiB (the servers' processes and the tool
// schemas the app-server keeps), memory the gate's admission line cannot see; and Claude
// Code's LSP plugins would start a language server over a whole tree. nts agents need
// only Signalbox's tool mount, which each harness receives as its own launch config.
import { execFileSync } from "node:child_process";
import { readFileSync } from "node:fs";
import { homedir } from "node:os";
import { join } from "node:path";
import type { AgentEnvironment } from "@signalbox/kit/orchestration/agents";

/** The variables asdf's exec sets for the program it runs. */
const EXEC_VARIABLES = ["ASDF_INSTALL_TYPE", "ASDF_INSTALL_VERSION", "ASDF_INSTALL_PATH"];

/** What the user's own harness configuration would add to every agent session. */
export interface UserHarnessConfig {
  /** Codex's MCP servers, from every config layer (/etc/codex, $CODEX_HOME). */
  readonly codexMcpServers: readonly string[];
  /** Claude Code's enabled plugins (`enabledPlugins` in its user settings). */
  readonly claudePlugins: readonly string[];
}

/** How nts's Codex sessions are set, beyond the user's own configuration. */
export interface CodexSettings {
  /** The context size, in tokens, at which a session compacts its conversation. */
  readonly compactTokens?: number;
}

export function agentEnvironment(
  env: NodeJS.ProcessEnv = process.env,
  user: UserHarnessConfig = userHarnessConfig(env),
  codex: CodexSettings = {},
): AgentEnvironment {
  if (
    codex.compactTokens !== undefined &&
    !(Number.isSafeInteger(codex.compactTokens) && codex.compactTokens > 0)
  )
    throw new Error(
      `codexCompactTokens must be a positive whole number, not ${codex.compactTokens}`,
    );
  const data = env.ASDF_DATA_DIR ?? join(homedir(), ".asdf");
  const installs = join(data, "installs") + "/";
  const plugins = join(data, "plugins") + "/";
  // An install's own directories, and a plugin's shims, are on PATH only through exec:
  // asdf's own setup puts only its shims directory there.
  const injected = (entry: string) =>
    entry.startsWith(installs) || (entry.startsWith(plugins) && entry.endsWith("/shims"));
  const variables = {
    ...(env.PATH === undefined
      ? {}
      : {
          PATH: env.PATH.split(":")
            .filter((entry) => !injected(entry))
            .join(":"),
        }),
    // Which Codex account the agents use: its home holds the login. Sessions start from
    // the tmux server's environment, so the host's own choice is passed on by name.
    ...(env.CODEX_HOME === undefined ? {} : { CODEX_HOME: env.CODEX_HOME }),
  };
  return {
    ...(Object.keys(variables).length ? { env: variables } : {}),
    unsetEnv: EXEC_VARIABLES,
    // Codex has no allowlist of MCP servers, and an empty `mcp_servers` table merges
    // into the configured one; each server is disabled by name. The ChatGPT apps
    // connector (codex_apps) is a feature, not a configured server.
    codexServerArgs: [
      ...user.codexMcpServers.flatMap((name) => [
        "-c",
        `mcp_servers.${tomlKey(name)}.enabled=false`,
      ]),
      "--disable",
      "apps",
      // Codex reads 32 KiB of project instructions by default and drops the rest;
      // nts's AGENTS.md is longer.
      "-c",
      "project_doc_max_bytes=131072",
      // Codex compacts near the model's window by default, and every call resends the whole
      // context: a smaller limit makes each call of a long session cheaper.
      ...(codex.compactTokens === undefined
        ? []
        : ["-c", `model_auto_compact_token_limit=${codex.compactTokens}`]),
    ],
    claudeArgs: ["--strict-mcp-config"],
    ...(user.claudePlugins.length
      ? {
          claudeSettings: {
            enabledPlugins: Object.fromEntries(user.claudePlugins.map((id) => [id, false])),
          },
        }
      : {}),
  };
}

/** A Codex `-c` path segment: bare keys only, since the override splits on dots. */
function tomlKey(name: string): string {
  if (!/^[A-Za-z0-9_-]+$/.test(name))
    throw new Error(`Codex MCP server ${JSON.stringify(name)} cannot be named in a -c override`);
  return name;
}

/** Reads the user's harness configuration the way each harness does: Codex lists its own
 * MCP servers (every layer, plugins' included); Claude Code's settings are JSON. */
export function userHarnessConfig(env: NodeJS.ProcessEnv): UserHarnessConfig {
  return { codexMcpServers: codexMcpServers(env), claudePlugins: claudePlugins(env) };
}

function codexMcpServers(env: NodeJS.ProcessEnv): string[] {
  let listing: string;
  try {
    listing = execFileSync("codex", ["mcp", "list", "--json"], {
      env,
      encoding: "utf8",
      timeout: 30_000,
      stdio: ["ignore", "pipe", "pipe"],
    });
  } catch (error) {
    // No Codex on this machine: it has no servers to disable, and no Codex agent runs.
    if ((error as NodeJS.ErrnoException).code === "ENOENT") return [];
    throw new Error(`codex mcp list --json failed: ${(error as Error).message}`, { cause: error });
  }
  return (JSON.parse(listing) as { name: string }[]).map((server) => server.name);
}

function claudePlugins(env: NodeJS.ProcessEnv): string[] {
  const directory = env.CLAUDE_CONFIG_DIR ?? join(env.HOME ?? homedir(), ".claude");
  let text: string;
  try {
    text = readFileSync(join(directory, "settings.json"), "utf8");
  } catch (error) {
    if ((error as NodeJS.ErrnoException).code === "ENOENT") return [];
    throw error;
  }
  const enabled = (JSON.parse(text) as { enabledPlugins?: Record<string, boolean> }).enabledPlugins;
  return Object.entries(enabled ?? {})
    .filter(([, on]) => on)
    .map(([id]) => id);
}
