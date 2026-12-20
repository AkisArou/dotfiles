// c-interop's verbs for sbn: the kit's, and the task board's (sbn task ...).
import { gitProjectCli } from "@signalbox/kit/project/cli";

process.exitCode = await gitProjectCli(process.argv.slice(2), new URL("../", import.meta.url));
