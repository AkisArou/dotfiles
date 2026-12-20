// c-interop's host: the kit's git project, configured by project.json.
import { serveGitProject } from "@signalbox/kit/project/git";

await serveGitProject(new URL("./", import.meta.url));
