#!/usr/bin/env bash
set -euo pipefail

# Reproducible Linux portion of the standalone desktop QA checklist.
# The graphical launch and sign-in/guest flows remain manual because they need
# a desktop session and the platform's keychain.

repo_root=$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)
cd "$repo_root"

command -v node >/dev/null || { echo "node is required" >&2; exit 1; }
command -v pnpm >/dev/null || { echo "pnpm is required" >&2; exit 1; }
command -v cargo >/dev/null || { echo "cargo is required" >&2; exit 1; }

pnpm --version
node --version
rustc --version

pnpm --filter @hanzodev/desktop test
pnpm run build:desktop

echo "Desktop build and Rust tests passed."
echo "Manual follow-up: launch the packaged app and verify signed-in and guest local mode, workspace opening, and the embedded terminal."
