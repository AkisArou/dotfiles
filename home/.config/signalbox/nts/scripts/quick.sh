#!/usr/bin/env bash
# The landing's cheap checks (15 to 20 s; up to 45 s for a tooling change), run in a pool tree on its committed HEAD by the
# sprint workflow's quick check (orchestration/quick-check.ts), and by hand through
# ~/.cache/nts-scratch/coordinator/quick.sh, a link to this file.
#
#   quick.sh [--state] [commit]   with a commit, the tree's HEAD must be it;
#                                 --state looks only at what git answers at once
#
# Exit 0: all pass. 1: a check failed; its output is shown and the last line names it.
# 2: the tree is not in a state to check. 3: the checks could not run.
set -uo pipefail
state=
[[ ${1:-} != --state ]] || { state=1; shift; }
[[ $(pwd -P) == */nts-pool/* ]] || { echo "run it from your pool tree"; exit 2; }
[[ -z $(git --no-optional-locks status --porcelain --untracked-files=normal) ]] || { echo "uncommitted changes: commit first"; exit 2; }
head=$(git --no-optional-locks rev-parse HEAD) || exit 2
[[ -z ${1:-} || $head == "$1" ]] || { echo "the tree's HEAD is $head, not $1"; exit 2; }
[[ -z $state ]] || exit 0

scratch=${XDG_CACHE_HOME:-$HOME/.cache}/nts-scratch/coordinator
mkdir -p "$scratch" && out=$(mktemp -d "$scratch/quick.XXXXXX") || { echo "no scratch in $scratch"; exit 3; }
trap 'rm -r -- "$out"' EXIT
export out
checks=(
  "jvm-members|tooling/jvm/members.ts --check"
  "test-layout|tooling/gate/test-layout.ts"
  "rustfmt|tooling/gate/format-checks.ts rustfmt"
  "benchmark-identities|tooling/bench/build-records.ts --check-identities"
  "config|tooling/config/audit.mjs"
  "test-timing|tooling/gate/test-timing.ts"
  "old-paths|tooling/migrate/old-paths.ts"
  "licenses|tooling/licenses/licenses.ts --check"
)
# The C runtime's formatting, over the files the gate's format step reads.
mapfile -t runtime < <(git --no-optional-locks diff --name-only --diff-filter=d main...HEAD -- \
  ':(glob)runtime/c/*.'{c,h} ':(glob)runtime/c/tests/*.c')
((${#runtime[@]})) && checks+=("format|tooling/gate/format-checks.ts format ${runtime[*]}")
# The TypeScript suite, run on the laptops for a compiler or runtime change: this reads its result.
checks+=("records-evidence|$(dirname "$(readlink -f "$0")")/records-evidence.ts")
# Slower ones (10 to 40 s) that only a change to tooling's own scripts can fail. A program list or a
# register there is none: the audit compares with main's newest debt, so on an older base it failed
# compiler changes for what main had since removed.
if ! git --no-optional-locks diff --quiet main...HEAD -- \
  ':(glob)tooling/**/*.'{ts,js,mjs,cjs,sh,json}; then
  checks+=("tooling-types|tooling/gate/tooling-types.ts" "test-host|tooling/gate/test-host-audit.ts")
fi
# Going with the traced Rust test selection (#1866); trees from before it still land by it.
for going in rust-runtime-structure crate-rules; do
  [[ -e tooling/gate/$going.ts ]] && checks+=("$going|tooling/gate/$going.ts")
done
# A new or edited program that refuses its own functions (the landing's example-refusals step).
# It needs the tree's build; without one the landing is the first to look.
mapfile -t programs < <(git --no-optional-locks diff --name-only --diff-filter=d main...HEAD -- tests/programs |
  cut -d/ -f1-3 | sort -u | while read -r program; do [[ -e $program/tsconfig.json ]] && echo "$program"; done)
if ((${#programs[@]})); then
  if [[ -x target/release/nts ]]; then
    here=$(dirname "$(readlink -f "$0")")
    checks+=("example-refusals|$here/changed-refusals.ts ./target/release/nts ${programs[*]}")
  else echo "NOT CHECKED example-refusals: no target/release/nts here to run ${#programs[@]} changed program(s)"; fi
fi
# Each check says its whole result in one write, so parallel ones never interleave.
printf '%s\n' "${checks[@]}" | taskset -c 0-3,6-31 nice -n 19 xargs -d '\n' -P 4 -I{} bash -c '
  name=${1%%|*}; read -ra command <<< "${1#*|}"
  if node "${command[@]}" > "$out/$name.log" 2>&1; then echo "PASS $name"
  else echo "$name" >> "$out/failed"; printf "FAIL %s\n%s\n" "$name" "$(tail -n 40 "$out/$name.log")"; fi' _ {} ||
  { echo "the checks could not all run"; exit 3; }
# test-host compares with main's newest debt: a tree on an older base is red for files main has since
# mended. Only a file this branch changed is its failure; the landing audits the merged tree.
if [[ -e $out/failed ]] && grep -qx test-host "$out/failed" &&
  ! git --no-optional-locks diff --name-only main...HEAD | grep -qFf - "$out/test-host.log"; then
  echo "test-host names no file of this branch: main's list is newer than its base, not a failure"
  sed -i '/^test-host$/d' "$out/failed"
fi
[[ -s $out/failed ]] || exit 0
echo "Failed: $(sort "$out/failed" | paste -sd ' ')"
exit 1
