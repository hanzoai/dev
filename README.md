<p align="center">
  <a href="https://hanzo.ai">
    <img src="./assets/prod/hanzo-black-web-icon-192x192.png" width="80" height="80" alt="Hanzo Dev logo" />
  </a>
</p>

<h1 align="center">&lt;/&gt; Hanzo Dev</h1>

[![Open in Hanzo](https://hanzo.app/badges/open-in-hanzo.svg)](https://hanzo.app/dev/open?repo=github.com/hanzoai/dev&ref=main&action=open) [![Edit with Hanzo](https://hanzo.app/badges/edit-with-hanzo.svg)](https://hanzo.app/dev/open?repo=github.com/hanzoai/dev&ref=main&action=edit) [![Deploy with Hanzo](https://hanzo.app/badges/deploy-with-hanzo.svg)](https://hanzo.app/dev/open?repo=github.com/hanzoai/dev&ref=main&action=deploy)

<p align="center">The unified multi-agent control plane for coding agents across Desktop, Web, Mobile, and Cloud.</p>

<p align="center">
  <a href="https://github.com/hanzoai/dev/releases/latest">Download for desktop</a> ·
  <a href="https://hanzo.app/dev">Web</a> ·
  <a href="./docs/user/install.md">Install guide</a> ·
  <a href="https://hanzo.ai/security">Security</a>
</p>

> Hanzo Dev v1, the terminal agent, lives at [hanzoai/dev-v1](https://github.com/hanzoai/dev-v1). The command line going forward is `hanzo`.

Hanzo Dev runs every coding agent on your machine—and connects to your local `hanzod` private AI node or `hanzo.ai` cloud account—in one unified interface. Start a thread at your desk, jump directly into **Hanzo IDE**, or approve the next step from your phone.

It works out-of-the-box with **Hanzo (`hanzo` / `hanzod`)**, **Claude Code**, **Codex**, **Cursor**, **OpenCode**, **Grok Build**, **Antigravity**, **Kiro**, **Pi**, **Muse Code**, **fx**, and any [ACP](./docs/user/providers-acp.md) agent.

## Features

- **Every agent & account in one place.** Auto-discovers installed agents and logged-in accounts on your computer. Switch models mid-thread or hand tasks across agents.
- **Local Private AI (`hanzod`) + Cloud (`hanzo.ai`).** Connect directly to your local `hanzod` runtime (`http://127.0.0.1:9630` / `http://127.0.0.1:3690`) or sign in with your `hanzo.ai` account.
- **One-click "Open in Hanzo IDE".** Jump from any thread or git worktree in Hanzo Dev straight into `/Applications/Hanzo IDE.app` (or Cursor, VS Code, Zed, Ghostty, Xcode).
- **Real-Time Voice & Dictation.** Integrated voice prompt dictation with optional hands-free macOS menu bar shortcut support.
- **Built-in Git Worktrees & Diff Review.** Isolate agent threads in dedicated git worktrees, inspect diffs, and commit/PR in one click.

## Running Locally

Install the Node.js and pnpm versions in [package.json](./package.json). For the
native desktop app, install Rust with rustup. Cargo uses the repository's
pinned [Rust toolchain](./rust-toolchain.toml).

On Ubuntu 24.04, install the desktop system libraries before running
`build:desktop`:

```bash
sudo apt-get update
sudo apt-get install -y build-essential pkg-config libwebkit2gtk-4.1-dev \
  libayatana-appindicator3-dev librsvg2-dev libxdo-dev libssl-dev libsecret-1-dev
```

On macOS, install the Xcode command-line tools with `xcode-select --install`.
On Windows, install the MSVC C++ build tools and the WebView2 runtime.

```bash
git clone https://github.com/hanzoai/dev.git
cd dev
COREPACK_ENABLE_DOWNLOAD_PROMPT=0 pnpm install

# Build & launch the production-bundled native desktop app (fastest, zero HMR lag)
COREPACK_ENABLE_DOWNLOAD_PROMPT=0 pnpm run build:desktop
COREPACK_ENABLE_DOWNLOAD_PROMPT=0 pnpm run start:desktop

# Or launch with live Vite HMR watchers for UI development
COREPACK_ENABLE_DOWNLOAD_PROMPT=0 pnpm run dev:desktop

# Or run web + orchestration server directly in your browser (http://127.0.0.1:5733)
COREPACK_ENABLE_DOWNLOAD_PROMPT=0 pnpm run dev
```

- **Desktop App**: Launches native `Hanzo Dev` (**Rust Tauri v2 + WKWebView/Metal** shell, ~15 MB footprint, native OS Keychain IAM vault, monochrome dark/light UI, official Hanzo icon and menu bar)
- **Web Control Plane**: `http://127.0.0.1:5733` (if running `dev:desktop` and opening in Safari/Chrome, run `node apps/server/dist/bin.mjs pair --base-dir ~/.hanzo-dev` for a local pairing URL)
- **Orchestration Server**: `http://127.0.0.1:13773`

### Desktop smoke check

Use a disposable project folder and launch the desktop build from a fresh app
profile. On macOS and Linux, for example:

```bash
profile="$(mktemp -d)"
HANZO_DEV_HOME="$profile" pnpm run start:desktop
```

1. Choose **Continue without signing in**. Add the test folder as a local
   project, start a thread, and open its embedded terminal. Run `pwd` and
   confirm it prints the test folder. Restart the desktop app with the same
   profile and check that the project is still available.
2. Launch with a second fresh profile. Sign in with a Hanzo ID test account
   and confirm the browser callback returns to the desktop app. Open the test
   folder and repeat the terminal check while signed in.

## License

MIT Licensed — Copyright (c) 2026 Hanzo AI Inc. See [LICENSE](./LICENSE).
