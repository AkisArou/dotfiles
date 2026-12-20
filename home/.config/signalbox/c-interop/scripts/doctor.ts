// What this machine still lacks for c-interop (sbn doctor), read-only.
import { gitProjectDoctor } from "@signalbox/kit/project/doctor";

process.exitCode = await gitProjectDoctor(new URL("../", import.meta.url));
