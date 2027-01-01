import { test } from "node:test";
import assert from "node:assert/strict";
import { agentEnvironment } from "./agent-environment.ts";

const none = { codexMcpServers: [], claudePlugins: [] };

test("agents' PATH drops what asdf's exec of the host's node put ahead of its shims", () => {
  const environment = agentEnvironment(
    {
      ASDF_DATA_DIR: "/home/u/.asdf",
      PATH: [
        "/home/u/.asdf/plugins/nodejs/shims",
        "/home/u/.asdf/installs/nodejs/26.13.1/bin",
        "/home/u/.local/bin",
        "/home/u/.asdf/shims",
        "/home/u/.asdf/plugins/nodejs/bin",
        "/usr/bin",
      ].join(":"),
      ASDF_INSTALL_VERSION: "26.13.1",
    },
    none,
  );
  assert.deepEqual(environment.env, {
    PATH: "/home/u/.local/bin:/home/u/.asdf/shims:/home/u/.asdf/plugins/nodejs/bin:/usr/bin",
  });
  assert.deepEqual(environment.unsetEnv, [
    "ASDF_INSTALL_TYPE",
    "ASDF_INSTALL_VERSION",
    "ASDF_INSTALL_PATH",
  ]);
});

test("a host started without asdf's exec keeps its PATH, and one without PATH sets none", () => {
  const PATH = "/home/u/.local/bin:/home/u/.asdf/shims:/usr/bin";
  assert.deepEqual(agentEnvironment({ ASDF_DATA_DIR: "/home/u/.asdf", PATH }, none).env, { PATH });
  assert.equal(agentEnvironment({}, none).env, undefined);
});

test("agents use the Codex account the host names, by its home", () => {
  assert.deepEqual(agentEnvironment({ CODEX_HOME: "/home/u/.codex-work" }, none).env, {
    CODEX_HOME: "/home/u/.codex-work",
  });
});

test("agents start without the user's MCP servers and plugins, keeping Signalbox's mount", () => {
  const environment = agentEnvironment(
    { PATH: "/usr/bin" },
    {
      codexMcpServers: ["chrome-devtools", "expo"],
      claudePlugins: ["rust-analyzer-lsp@claude-plugins-official"],
    },
  );
  // Codex: each configured server disabled on the app-server; the mount is thread config.
  assert.deepEqual(environment.codexServerArgs, [
    "-c",
    "mcp_servers.chrome-devtools.enabled=false",
    "-c",
    "mcp_servers.expo.enabled=false",
    "--disable",
    "apps",
    "-c",
    "project_doc_max_bytes=131072",
  ]);
  // Claude Code: only the --mcp-config Signalbox passes loads.
  assert.deepEqual(environment.claudeArgs, ["--strict-mcp-config"]);
  assert.deepEqual(environment.claudeSettings, {
    enabledPlugins: { "rust-analyzer-lsp@claude-plugins-official": false },
  });
  assert.equal(
    agentEnvironment({}, { codexMcpServers: [], claudePlugins: [] }).claudeSettings,
    undefined,
  );
  assert.throws(
    () => agentEnvironment({}, { codexMcpServers: ["a.b"], claudePlugins: [] }),
    /cannot be named/,
  );
});

test("project.json's compaction limit is set on every Codex session's app-server", () => {
  const none = { codexMcpServers: [], claudePlugins: [] };
  assert.deepEqual(
    agentEnvironment({}, none, { compactTokens: 200_000 }).codexServerArgs?.slice(-2),
    ["-c", "model_auto_compact_token_limit=200000"],
  );
  assert.ok(
    !agentEnvironment({}, none).codexServerArgs?.some((arg) =>
      arg.startsWith("model_auto_compact"),
    ),
    "Codex's own limit when the project sets none",
  );
  for (const bad of [0, -1, 1.5, Number.NaN])
    assert.throws(
      () => agentEnvironment({}, none, { compactTokens: bad }),
      /positive whole number/,
    );
});
