/** @jsxImportSource @opentui/react */
// c-interop's terminal app: the kit's pages.
import { useProject } from "@signalbox/kit/shared/use-project";
import { agentsTuiPage, needsYouTuiPage, nowTuiPage, tasksTuiPage } from "@signalbox/kit/tui/pages";
import type { TuiApp } from "@signalbox/kit/tui/pages";
import { runTerminalApp } from "@signalbox/kit/tui/run";

type Project = ReturnType<typeof useProject>;
const app: TuiApp<Project> = {
  name: "c-interop",
  useProject,
  pages: [nowTuiPage<Project>(), needsYouTuiPage, tasksTuiPage, agentsTuiPage],
};

// scripts/tui.ts (the kit's launcher) passes this project's host, or sbn --api's.
const api = process.env.SIGNALBOX_API_URL;
if (!api) throw new Error("SIGNALBOX_API_URL names the host; start the TUI with sbn");
await runTerminalApp(app, { api });
