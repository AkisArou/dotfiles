// c-interop's pages in the Signalbox console: the kit's standard ones.
import { useProject } from "@signalbox/kit/shared/use-project";
import { consoleProject } from "@signalbox/kit/web/console";
import { agentsPage, needsYouPage, nowPage, tasksPage } from "@signalbox/kit/web/standard-pages";

type Project = ReturnType<typeof useProject>;
export default consoleProject<Project>({
  useProject,
  pages: [nowPage<Project>(), needsYouPage, tasksPage, agentsPage],
});
