# c-interop on Signalbox

Made by `sbn init`. The kit's git project (`@signalbox/kit/project/git`) runs it;
`project.json` says everything it needs, and `settings.json` its workers and models.

| project.json   | What                                                                 |
| -------------- | -------------------------------------------------------------------- |
| `tasks`        | `"local"`: this machine's board (`sbn task ...`), or `{ "github": "owner/name" }` |
| `setup`        | run in each new task tree and before the check (an install)          |
| `check`        | what a reviewed change must pass before it is pushed; none lands it as reviewed |
| `coordinator`  | `true`: the coordinator writes, assigns and steers the tasks; `false`: you do (`sbn assign <n>`) |
| `instructions` | the repository's rules for its agents (`AGENTS.md`)                  |

    sbn task add <title...> [--body <text>]   a task on the board
    sbn assign <n>                            a worker takes it
    sbn                                       the terminal app; sbn web, the console
    sbn doctor                                what this machine still lacks
