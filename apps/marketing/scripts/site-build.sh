#!/bin/sh
# The Sites-plane build of this app (hanzo.yml site-build), run from the repo
# root by hanzoai/ci. pnpm and vp come from a throwaway prefix: the runner's
# corepack shim cannot fetch this repo's pinned pnpm, and a global install
# would change the Node toolcache other jobs on the runner share.
set -eu
pnpm_version=$(node -p 'require("./package.json").packageManager.split("@")[1]')
tools=$(mktemp -d)
trap 'rm -rf "$tools"' EXIT
npm install --no-save --no-audit --no-fund --prefix "$tools" "pnpm@$pnpm_version" vite-plus >/dev/null
PATH="$tools/node_modules/.bin:$PATH"
export PATH
pnpm --version
vp install --filter '@hanzo/dev-marketing...'
vp run --filter @hanzo/dev-marketing build
