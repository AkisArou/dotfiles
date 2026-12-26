#!/bin/sh

# This file must be sourced:
#   . ./build-from-source.sh
#
# Requires the following variables to be set before sourcing:
#   INSTALL_DIR
#   REPO_URL
#   NAME
#   BUILD_CALLBACK                   (name of the function)
#   BUILD_OUTPUT (optional)          (installed executable)
#   POST_BUILD_CALLBACK (optional)   (name of the function)

# Ensure required vars exist
if [ -z "$INSTALL_DIR" ] || [ -z "$REPO_URL" ] || [ -z "$NAME" ] || [ -z "$BUILD_CALLBACK" ]; then
  echo "Error: Required variables are not set:"
  echo "  INSTALL_DIR, REPO_URL, NAME, BUILD_CALLBACK"
  return 1
fi

# Ensure callback function exists
if ! command -v "$BUILD_CALLBACK" >/dev/null 2>&1; then
  echo "Error: Build callback '$BUILD_CALLBACK' is not defined."
  return 1
fi

updated=false
if [ ! -d "$INSTALL_DIR" ]; then
  echo "$NAME not found. Cloning and building..."
  git clone --depth=1 "$REPO_URL" "$INSTALL_DIR" || return 1
  cd "$INSTALL_DIR" || return 1
else
  echo "Checking for $NAME updates..."
  cd "$INSTALL_DIR" || return 1
  git fetch || return 1
  LOCAL_HASH=$(git rev-parse HEAD) || return 1
  REMOTE_HASH=$(git rev-parse '@{u}') || return 1
  if [ "$LOCAL_HASH" != "$REMOTE_HASH" ]; then
    if ! git merge-base --is-ancestor HEAD "$REMOTE_HASH"; then
      echo "Local changes diverged from remote for $NAME. Manual intervention required." >&2
      return 1
    fi
    git pull --rebase || return 1
    updated=true
  fi
fi

# A successful fetch does not mean this revision was built. Retry failures
# even when an older executable still exists and HEAD hasn't moved.
revision=$(git rev-parse HEAD) || return 1
stamp=$(git rev-parse --git-path dotfiles-built-revision) || return 1
if [ -f "$stamp" ] && [ "$(cat "$stamp")" = "$revision" ] &&
   { [ -z "${BUILD_OUTPUT:-}" ] || [ -x "$BUILD_OUTPUT" ]; }; then
  echo "$NAME is already up to date."
  return 0
fi

echo "Building $NAME..."
"$BUILD_CALLBACK" || return 1
printf '%s\n' "$revision" > "$stamp" || return 1

if [ "$updated" = true ] && [ -n "${POST_BUILD_CALLBACK:-}" ]; then
  "$POST_BUILD_CALLBACK" || return 1
fi

echo "$NAME is installed and up-to-date."
