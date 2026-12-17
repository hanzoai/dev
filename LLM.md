# Hanzo Dev

Hanzo Dev (`github.com/hanzoai/dev`, renamed from `hanzoai/dev-desktop`) is a minimal GUI for coding agents. A Node server wraps Hanzo's native coding agents (`Hanzo` via `hanzo-dev serve` / `dev serve`, and `Hanzo Gen` via `hanzoai/gen` / `gen`) first and foremost, alongside external provider CLIs and agents (Codex, Claude Code, Cursor, Grok, OpenCode, Antigravity, Kiro, Pi, Muse Code, fx), serving web, desktop, and mobile (`iOS` & `Android`) clients over ZAP.

Related repos: `hanzoai/dev-v1` is the old Rust terminal agent; the CLI going forward is `hanzo`. `hanzo-inc/dev` is the wasm runtime behind cloud `/v1/dev`.

You can think of Hanzo Dev as an open source "bring-your-own-subscription" alternative to apps like Claude Desktop, Codex App, Cursor Glass and Conductor.

## What makes Hanzo Dev special?

We have over 500,000 users who love Hanzo Dev. It's important we maintain the things they love as we continue to iterate on the product. Here's a brief list of the things we can never compromise on.

### 1. Open at the core

Hanzo Dev is truly open. We share our roadmap, we share how we think about things, and of course we share all our code. A large number of our users run forks. We work in the open, and should strive to stay that way.

### 2. Performance without compromise

Lots of apps have gotten bogged down with bad tech decisions and "slop". We have not, and we're proud of the performance of Hanzo Dev. We regularly audit for performance regressions, often caused by sending too much data over the wire, css animations causing gpu spikes, lists being hard to render, and more. Make sure all changes are considerate of performance impact.

### 3. Remote ready

The architecture of Hanzo Dev's ZAP transport layer (`hanzo`) enables a lot of awesome remote features. These have become core to the product. Whether users are connecting directly over their local network, using Tailscale, or leaning in fully with Hanzo Link (our tunnel solution, also in this repo), we need to make sure new features are properly supported.

### 4. Multi-surface

Hanzo Dev has 3 key app surfaces: **web**, **desktop**, and **mobile**.

**Web** is kind of two surfaces, as we have the public facing "hanzo.bot" as well as locally hosting the web app through the `hanzo` command. Both need to be supported by all new features where reasonable.

**Desktop** is the main surface most users install first. It is a native **Rust Tauri v2** application (`apps/desktop/src-tauri`) using OS-native webviews (`WKWebView`/Metal on macOS, WebView2 on Windows, WebKitGTK on Linux) and supervises the local orchestration backend. The desktop app can also serve as a host environment for remote connections from `hanzo.bot` or the mobile app.

**Mobile** is a React Native app for both iOS and Android, available on the App Store and Google Play. The mobile app allows for connecting to any Hanzo Dev server to control work remotely.

The mobile app is the one Hanzo app (display name "Hanzo", default icon the Hanzo H). Its phone drawer is hanzo.app's sidebar: New chat, then Chat (default landing), Dev, Design, Library, Tabs, then Recents (cloud chat threads), then the account. Dev holds the thread, pull request, issue, usage and linked Mac lists. Design, Library and Tabs are hanzo.ai routes in a web view (`WorkspaceWebSection`) that receives the active account's tokens in the `hanzo_iam_*` localStorage keys hanzo.app reads (`workspace-web.logic.ts`). Section model: `apps/mobile/src/features/layout/workspace/workspace-section.logic.ts`.

## Engineering Philosophy

Prefer ambitious ideas, simple systems, and software that feels obvious. Do not preserve complexity just because it already exists. Do not introduce machinery because it looks architecturally impressive. Understand the real constraint, then fight for the smallest model that makes the correct behavior unsurprising.

Channel both "measure twice, cut once" and "yagni". Fight scope creep. Try to honor the dev's intent in both a minimal and realistic fashion.

The rest of this document is meant to help you navigate the codebase and make changes effectively. Think of these instructions less as "hard rules", more as "good defaults". The developer's preferences should be able to override anything here.

Of note: Most Hanzo Dev contributions will come from Hanzo Dev itself, often controlled remotely. This means you should be careful about accessing data, killing dev servers, and other things that may damage the Hanzo Dev instance that the contributor is using.

## A small glossary

We need to be on the same page with terminology. When communicating, use this language:

- **you** means the agent reading this file and changing Hanzo Dev.
- **we, us, and maintainers** mean the Hanzo AI engineering team building Hanzo Dev.
- **user** means the person using Hanzo Dev to direct coding agents.
- **agent** means the coding agent a user runs inside Hanzo Dev. Depending on context, that may also include you.
- **provider** means the agent runtime or harness Hanzo Dev talks to, such as Codex, Claude, Cursor, or OpenCode.
- **client** means the web, desktop, or mobile UI.
- **environment** means one running Hanzo server and the machine, filesystem, provider credentials, and state it owns.
- **project** means an environment-local workspace record rooted at a directory.
- **thread** means the durable conversation and work history for a project.
- **turn** means one user-to-agent cycle, including follow-up work such as checkpointing.
- **Hanzo home** means the base data directory. Runtime state normally lives below its userdata directory.

## The three ways to hurt yourself

1. **Killing by pattern.** Never `pkill -f`, `pgrep | kill`, or `kill` a PID you found by matching a name, path, or worktree string. Your own agent process has this worktree's path in its argv, and this machine runs several other dev servers at once. Kill only a PID you captured at spawn, or the owner of your port from `ss -H -ltnp` after confirming `/proc/<pid>/cwd` is your worktree.
2. **Writing to the live install.** `~/.hanzo-dev/userdata` is the developer's real Hanzo Dev database, in use while you work. Reading it and copying from it are fine, and a good way to get real test data (see Test data). Never start a server against it, never open it read-write, never clean it up.
3. **Baking in origins.** Never set `VITE_HTTP_URL` or `VITE_WS_URL` for dev. Dev is single-origin and Vite proxies the prefixes in `packages/shared/src/devProxy.ts`. Setting them bakes localhost into the bundle and silently breaks every remote browser.

## Hit every surface

The most common defect in this repo is a change that works on the path you tested and is missing everywhere else. Before calling frontend work done, walk this list and say which entries applied:

- **Entry points.** A behavior reachable from the chat view is usually also reachable from Settings, the command palette, and a keybinding. Fixing one is not fixing the feature.
- **Clients.** Web, desktop (native Rust Tauri v2 host in `apps/desktop/src-tauri` wrapping `apps/web` + injecting `window.desktopBridge`), and mobile (React Native, separate navigation). Shared logic lives in `packages/client-runtime`
- **Providers.** Hanzo (`hanzo`), Hanzo Gen (`hanzoGen`), Codex, Claude, Cursor, Grok, OpenCode, Antigravity, Kiro, Pi, Muse Code, fx, and ACP Registry each have an adapter. Provider-shaped features need a decision per adapter, even if the decision is "not supported here".
- **Agents.** A capability a user can trigger is usually one an agent should reach through MCP tools, and scheduled tasks run the same paths. That only works when it is a service method, not handler code.
- **Contracts.** Anything crossing the wire is typed in `packages/contracts`. Change the schema and the server, web, mobile, and desktop all follow.
- **Reverse states.** If you added a way in, add the way out and the way to see it. Snooze needs unsnooze. Close needs reopen. A one-way door is a bug.
- **Connection modes.** Local, remote/relay, and tunnel behave differently. Multi-device and multi-environment cases are real.
- **Languages.** User-facing text ships in every locale: translate new keys in `apps/{web,mobile}/src/i18n/translations` after `vp run i18n:generate` (`vp run i18n:check` gates it) and in `apps/marketing/src/i18n`.
- **Docs.** Check whether the change makes existing guidance inaccurate. Apply the [documentation rules](#documentation) before adding anything.

## Dev servers

- `vp i` installs. Worktrees get this from the hanzo.json setup script; if module resolution looks broken, it probably did not run.
- Setup runs in the background. While `.hanzo-dev/setup-running` names a live PID, wait for it and do not run `vp i`. It ends with `.hanzo-dev/setup-done` or `.hanzo-dev/setup-failed` (with the error tail). With no marker at all, setup never ran here, so run `vp i` yourself.
- `vp run dev` starts server and web. In a worktree, state defaults to that worktree's gitignored `.hanzo-dev`, which deliberately outranks an ambient `HANZO_DEV_HOME` so you cannot land on shared state by accident. An explicit `--home-dir` still wins.
- Ports derive from the worktree path and are stable across restarts, but read the real ones from the `[dev-runner]` line since occupied ports shift.
- Sharing over the tailnet is three steps: run `vp run dev --share` in the background, wait for the `pairingUrl:` line in its output, then give that full URL to an unpaired browser. Do not wire up `tailscale serve` by hand, open the URL yourself, or consume the user's pairing link. A browser with the reusable dev cookie can use the bare origin. If a normal one-time token was consumed, mint a fresh one with `node apps/server/src/bin.ts pair`. It carries standard scopes, while the startup URL carries admin scopes needed for Connections settings.
- To reuse web dev auth across worktrees, configure one fixed `HANZO_DEV_DEV_AUTH_TOKEN` in the main checkout's gitignored `.env`. The `hanzo.json` setup links that file into worktrees. Never commit or publish the token or a startup URL. See [Reusable dev credential](docs/operations/development.md#reusable-dev-credential).
- Stop what you started, by the PID you tracked. See rule 1. `vp` does not pass SIGTERM on, so signalling the `vp run dev` PID alone leaves Vite and the server running. Stop the background task with your harness's own stop, which ends the whole tree.
- Run dev servers, Metro, and builds from your own shell so they end with your session. Do not detach them with `systemd-run`, `nohup`, `setsid`, or `tmux` unless the user asks for one that outlives the session. Detached servers ran for weeks and filled RAM and swap. The dev runner stops itself above `--memory-limit-gb` (half of RAM, at most 16 GiB) on Linux.
- Need a second checkout? `git worktree add` it next to this worktree, not in `/tmp`. Remove it when done.

## Test data

An empty database is a bad test. Seed your worktree's `.hanzo-dev` with a copy of real data instead of pointing at live state:

- The first `vp run dev` in a worktree does this for you when its database is missing and the source is at most 500 MiB. Larger sources warn and dev starts with an empty database. `--no-seed` or `HANZO_DEV_DEV_SEED=0` skips seeding. Manual migration still accepts larger sources and may use substantial disk space before pruning.
- Run `vp run migrate-dev-db` with your dev server stopped to refresh. It rebuilds `<worktree>/.hanzo-dev/userdata/statev2.sqlite` from a read-only snapshot of `~/.hanzo-dev/userdata/statev2.sqlite`, the developer's real data. It keeps recent projects and their stopped threads, and drops scheduled tasks, pending work, auth sessions, and links to other environments, so your dev server never runs the developer's agents or reaches their other machines. Raise `--projects` and `--threads-per-project` for more data.
- Refresh `statev2.sqlite`, not `state.sqlite`. The server copies the V1 `state.sqlite` only when `statev2.sqlite` is missing.
- Bring `secrets` and `settings.json` only if the flow under test needs them.
- Copy in, never symlink. Data flows one way: into your sandbox, never back out.

## Verifying

- Before you push, run `vp run check:changed`. It runs CI's fast checks for changed files: format, lint, knip, typecheck of affected packages and dependents, tests beside changes, and the cross-file checks those miss. CI still runs the full test suites.
- While you iterate, run `vp test run <files>`. For big files, add `-t "<name>"`.
- Use `vp run typecheck`; it caches per package. Each package runs `effect-tsgo tsrs --noEmit`, the Rust TypeScript 7 checker with Effect's diagnostics built in. There is no `typescript` package to run.
- Run `node -e` snippets from `apps/server` or the owning package. `effect` does not resolve from the repo root.
- Test behavior that can break, such as orchestration and event-sourcing, provider protocol translation, auth and permission guards, persistence and migrations, external-format parsing, race fixes, and the logic a bug fix changed. Leave out tests for what types already guarantee, trivial logic, copy text, smoke runs, mock-call mirrors, callback wiring, and props rendered to static markup.
- Extend before you add. When an existing test or table covers the behavior, add a row or an assertion there. Write a new `it` only when no case fits.
- Test at one layer: the lowest one that fails on `main`. Do not repeat the case in a wrapper test, at each call site, or in web and mobile copies of the same logic.
- Write a browser test only for behavior that needs a real browser: layout and scrolling, focus and pointer input, real workers, or a component wired to its hooks. Logic a component calls gets a unit test beside it (`*.logic.test.ts`). A browser test file spends seconds in CI loading its module graph before its first test runs; a unit test takes milliseconds.
- [Testing](docs/internals/testing.md) carries these same test rules, plus review guidance, for review bots. Change both together.
- **Do not run repo-wide checks.** No `vp check`, no `vp run -r test`, no `vp run -r typecheck` unless I ask. CI owns the full suite.
- Backend behavior changes ship with focused tests for that behavior.
- Proof for a bug fix depends on the bug. Logic, data, state, and protocol bugs get a failing test first (the fewest that fail on `main` for that reason, in an existing case of the module's test file where one fits), then the fix. Purely visual bugs (spacing, colour, alignment, a layout shift) get before/after captures as their proof and no test: do not add UI tests for nitpicks, and do not ask for one in review when a capture already shows it. A server-only fix with no visible surface ships the test plus a short runtime transcript. For a bug a user can reproduce in the web client, `vp run scenarios:prove` shows it failing on base and passing on the fix in the real app; see [Scenarios](docs/operations/scenarios.md).
- The server is event-sourced, and side effects run after the command commits. In tests, drain the effect worker (`OrchestrationEffectWorkerV2.drain`) or await the specific persisted event or `Deferred` that marks the milestone. Never wait on sleeps or polling. A test that needs a timeout to pass is wrong. Concretely:
  - `it.effect` runs on a `TestClock`; `Effect.sleep` only advances through `TestClock.adjust`. `it.live` is wall-clock and only for subprocess or network fixtures.
  - No `yieldNow` or `sleep` polling loops. Await the `Deferred`, take from the `Queue`, or drain the worker.
  - No per-test timeout argument or `retry`. The project timeout is the ceiling, and flaky tests are fixed, not retried.
  - No `performance.now()` or `Date.now()` deltas. Assert on events and counts, not elapsed time.
  - Browser tests assert through `expect.element` or `vi.waitFor`, never `requestAnimationFrame` or `transitionend`.
  - `vi.mock` factories must not spread a real module that pulls in Shiki or the diff workers.
  - `it.skip` and friends need a tracking issue on the line above: `// quarantine: #1234 <why>`.
  - Lint enforces this: `hanzo/no-test-timeout-or-unreasoned-skip`, `hanzo/no-frame-waits-in-browser-tests`, `hanzo/no-wall-clock-in-tests`, `hanzo/no-real-time-wait-in-tests`, `hanzo/no-polling-loop-in-tests`.
- Web browser tests are `*.browser.test.tsx` or `*.browser.test.ts` and render with `await using screen = await render(...)` from `apps/web/test/render.tsx`. `hanzo/require-disposable-render` errors on the old patterns.
  - Acquire what the test drives after mounting (fake timers it advances, spies it sets up after mounting) after the render, so it disposes before the unmount. Anything the first render reads comes before it.
  - A helper that renders and then waits or clicks puts the screen in an `AsyncDisposableStack` and `move()`s it out only on success, so a failed wait still unmounts.
  - `rerender` needs a fresh element on every call.
  - No lifecycle hooks and no module-level mutable state. Shared mock state that `vi.mock` factories read is reset by a `setup()` call at the top of the test.
  - `router` is on by default. Pass `router: false` only with a one-line comment saying why.

  ```tsx
  it("saves on Enter", async () => {
    const onSave = vi.fn();
    using _now = vi.spyOn(Date, "now").mockReturnValue(0);
    await using screen = await render(<TitleEditor onSave={onSave} />, { router: "/threads/1" });
    await userEvent.type(screen.getByRole("textbox"), "Title{Enter}");
    expect(onSave).toHaveBeenCalledWith("Title");
  });
  ```

- User-visible frontend changes should get one integrated pass in a real client: `test-hanzo-app` for web, `test-hanzo-mobile` for mobile. The primary agent does this once after integrating. Subagents do not launch their own dev servers.

- Real agent turns cost money. To watch a turn stream through the pipeline and UI, use the free `Replay (dev)` provider that `vp run dev` registers; [test-hanzo-app](.agents/skills/test-hanzo-app/SKILL.md) shows how to start one. Use a real provider only when the change depends on that provider's behavior, and then pick its cheapest model, such as Haiku for Claude or Luna for Codex.

For mobile verification, a missing or outdated native client is an install step, not a blocker. Run `vp run mobile:install <ios|android> [device-id]` on the device host before starting Metro; it targets the only booted simulator or connected Android device when the id is omitted. It installs the dev client for this checkout's native fingerprint from the shared cache in seconds and builds only when no machine has built it yet, so prefer it over `expo run:*`, `xcodebuild`, or `gradlew`, which rebuild from scratch. Its stdout is one JSON line; build output goes to the log it names. See `test-hanzo-mobile` for the full workflow.

## Evals

`evals/` checks how real models behave with Hanzo Dev's model-facing text: agent instructions, MCP tool descriptions and schemas, and generated titles. Before you change that text, read [evals/README.md](evals/README.md) and run the evals it names. When you fix a model behavior bug, add a case that fails before the fix.

## Pull requests

- Never make a PR unless the developer explicitly asks you to do so.
- `origin` is not always GitHub. Check `git remote get-url origin` before your first forge command and use that forge's CLI and skill. See [Forge mirror](docs/operations/development.md#forge-mirror-optional).
- Conventional commit titles, plain language: `fix(web): new threads no longer spike CPU`.
- Body: the problem in a sentence or two, then how you fixed it. End with the model and harness that did the work.
- UI changes need before/after images. Motion or timing needs a short video.
- Upload PR evidence to GitHub. Never commit PR-only screenshots or assets such as `.github/pr-assets/`.
- One request is one PR. Split it only when the maintainer asks. Outside contributions follow the stricter [one problem per PR](CONTRIBUTING.md#one-problem) rule.
- When babysitting: call `watch_pull_request` and end your turn. Hanzo Dev wakes you on checks, comments, or conflicts. Do not poll or sleep. Verify each bot finding against the source, fix real ones, dismiss false positives with a written reason. Stay quiet when nothing is new. Stop when the bots are green on the latest commit.

## Documentation

Most code changes do not need an internal documentation change. Agents can read the code.

- `docs/internals/` is for architectural decisions and their reasons, constraints that span components, and implementation traps that are hard to discover from the source. Before adding a paragraph, ask what a maintainer would get wrong without it. If reading the relevant code answers the question, leave it out.
- Do not document every feature, enumerate fields or methods, narrate control flow, maintain file catalogs, or append PR summaries. Types, tests, and code already record the implementation. The glossary defines shared vocabulary; it is not a feature index.
- A local reason the code can't show goes in a short nearby code comment. Use an internal doc when the reasoning crosses boundaries or needs context the code cannot carry well. Link to the relevant source instead of copying it.
- When a documented decision or constraint changes, rewrite or remove the affected text. Do not append another account of the new behavior. A new internal page needs a distinct, durable reason to exist.
- `docs/user/` helps users accomplish tasks. Give each major feature a concise section explaining what it does, how to start, and anything unintuitive. A settings path is useful; descriptions of visible buttons, icons, layouts, animations, or every UI state are not. Before adding text, ask what task or decision it helps the user with.
- Keep user docs in the shipped product's voice, without implementation details or contributor tooling. Update the relevant feature section when how to use it changes. A UI tweak does not need a documentation entry, and a new control does not need its own page.
- `docs/operations/` holds maintainer setup, release, and debugging procedures. Keep instructions for operating an installed Hanzo Dev server in the user guides.

## Plans and work artifacts

- Do not commit implementation plans, research notes, or agent scratch files. Keep temporary working material outside the worktree. `.plans/` is gitignored only as a safety net for legacy tooling.
- Track active maintainer work in the GitHub issue or project item that owns it. External proposals follow `CONTRIBUTING.md` and belong in Ideas discussions.
- A merged PR is the implementation record. Close or update its tracking item when the work lands; do not preserve a second checklist in the repository.

## How it works

Clients send typed requests over ZAP. The server turns them into _commands_. The _orchestrator_ (`apps/server/src/orchestration-v2/Orchestrator.ts`) serializes commands and decides _events_ without doing any I/O. The _event sink_ commits those events, the _projections_ the UI reads, the _command receipt_, and _outbox_ effects in one transaction. The _effect worker_ then runs the effects, such as starting a provider turn or capturing a checkpoint, and feeds results back as commands. Provider CLIs run as subprocesses; per-provider _adapters_ translate their native protocols into orchestration events. Each turn ends with a _checkpoint_, a hidden git ref, so the app can diff and restore.

Architecture and its constraints: `docs/internals/overview.md`. Glossary: `docs/internals/glossary.md`

## Where code lives

- `apps/server` - ZAP transport, orchestration, providers, checkpointing. Effect-heavy: read [Effect services](docs/internals/effect-services.md) before adding server code, and `.repos/effect/LLMS.md` for the Effect library itself.
- `apps/web` - React/Vite UI. `apps/desktop` wraps it, `apps/mobile` is React Native, `apps/marketing` is the site.
- `packages/contracts` - Effect/Schema contracts plus small derived helpers. No heavy runtime logic.
- `packages/shared` - shared runtime utils, subpath exports, no barrel.
- `packages/client-runtime` - client code shared by web and mobile.
- `.repos/` - vendored read-only references. Prefer their patterns over invented ones. Never edit or import from them. Sync with `vpr sync:repos` when bumping the matching dependency. If it is missing (sparse checkout), read a file with `git show origin/main:.repos/<path>`.

## Taste

- Complexity belongs at the adapter boundary. Orchestration stays pure, UI stays dumb.
- Client mutations use `createEnvironmentRpcCommand`. Add protected methods to `CLIENT_GUARDED_RPC_SCOPES` in contracts and use the command's `permissionAtom` for UI availability. Grants are checked at execution against the destination environment; the server remains authoritative. Keep raw RPC clients inside `rpc/`, and extend the permission behavior tests when adding a protected method.
- Server features are services; transports stay thin. A `ws.ts` RPC handler, ZAP session, HTTP route, or MCP tool decodes input, calls one service method, and maps errors. See [Effect services](docs/internals/effect-services.md).
- `apps/web/src/components/ui` exports own their look. Pick a `variant` or `size`; do not restyle one with `className`. If none fits and the look is a generic concept, add a variant to the component; a look that belongs to one feature stays in that feature's own component, not in `components/ui`. Layout classes (width, flex, margin, position) belong on the parent. `shadcn/no-restyle` fails lint on violations. See [Web UI](docs/internals/web-ui.md).
- Reusable Effect functions use `Effect.fn("Service.operation")` with a stable span name, not a
  function wrapping `Effect.gen`. Keep `Effect.gen` for inline programs and layer construction.
  Use `Effect.fnUntraced` only when spans would be too frequent (stream chunks, per-event
  projection, tight loops) or duplicate an existing tracing boundary; explain that choice nearby.
  Named `Effect.fn` creates a span; the unnamed form does not. Preserve existing span names and
  options, and pass combinators as additional function-builder arguments.
- Inferred types over annotations. `any` is the enemy.
- Default to no comment. Write one only for a constraint, an external quirk, or an invariant the code can't show, in one line where you can and four at most. Don't restate names or signatures, narrate steps, record history, or explain the fix you just made; the PR carries that. `hanzo/no-low-value-comments` enforces the length cap and the mechanical cases.
- React effects are for synchronizing with something outside React. Derive in render and act in handlers instead of syncing state, but don't hide real lifecycle work in refs or stores to dodge one. The `hanzo/no-unreasoned-state-sync` lint rule reports every effect; one that stays states its reason with `// oxlint-disable-next-line hanzo/no-unreasoned-state-sync -- <why>`.
- Our users drive agents all day and notice a dropped frame, a lying spinner, and a stale label. No continuously repainting animations; they peg the GPU on high-refresh displays.
- If a rule here fights the task in front of you, say so loudly and get a human sign-off before breaking it.

## Additional tips

- Security is important, but should not be over-indexed on, especially for dev mode/maintainer-only features.
- Before a security audit or triaging a vulnerability report, read [SECURITY.md](SECURITY.md) for the trust model and what is intended.

## Transport

ZAP is native everywhere. A client talks to an environment in ZAP messages: a u32-LE length plus one ZAP router envelope carrying one frame of the environment protocol (`packages/contracts`). No WebSocket bridges.

- Browser: ZAP over WebTransport (HTTP/3), `@zap-proto/web` (`packages/client-runtime/src/rpc/zapSocket.ts`, `zaps:` socket URLs).
- Local: a unix socket or loopback port, `HANZO_DEV_ZAP_SOCKET` / `HANZO_DEV_ZAP_PORT` (`apps/server/src/zap/`).
- Migrating to ZAP: the WebSocket RPC paths still in `ws.ts` and `session.ts` (desktop loopback, mobile, device, voice, preview, shell-snapshot streams). New work targets ZAP; do not add WebSocket paths.

## Cloud backend

`/v1/dev` (HIP-1330, amended by HIP-1350) is the one cloud backend for desktop, mobile, and web. `POST /v1/dev/sessions {runtime: sandbox|wasm|auto|source}` returns `{id, label, zap, sandbox?}`; the ZAP session is `https://zap.hanzo.ai/v1/dev/zap/<id>`. Linked sources live in `/v1/devices` (`apps/server/src/cloud/DesktopLink.ts`).

Provider policy (HIP-1350 table): a subscription login never leaves its device; an API key goes to Hanzo KMS once.

## Hard rules

- No brand names of other companies in user-facing copy, except as provider names.
- Commits are authored as `Zach Kelling <z@zeekay.io>` with the single trailer `Co-authored-by: Hanzo Dev <dev@hanzo.ai>`.
- Copy says "Done", not "Settled" (internal names unchanged).

## Native Hanzo Stack Integration (Agent, IAM Multi-Account & Mobile Remote Control)

- **Native Hanzo Agent (#1 Default Provider) & Hanzo Gen (`hanzoai/gen`, #2 Provider)**:
  - `HanzoDriver` (`apps/server/src/provider/Drivers/HanzoDriver.ts`, `driver: "hanzo"`, `instanceId: "hanzo"`) and `HanzoGenDriver` (`apps/server/src/provider/Drivers/HanzoGenDriver.ts`, `driver: "hanzoGen"`, `instanceId: "hanzoGen"`) are registered #1 and #2 in `BUILT_IN_DRIVERS`, `DEFAULT_ENABLED_DEFAULT_INSTANCES`, and `providerClients`, with crisp Hanzo H-mark icons and zero OpenAI Codex semver advisories.
  - Spawns `~/.local/bin/dev` (`dev serve` JSON-RPC over stdio) and `~/.local/bin/gen` (`hanzoai/gen`) with `DEV_HOME=~/.hanzo/dev`, defaulting new threads to `hanzo` + `enso-auto` (`enso-auto`, `enso-ultra`, `enso-max`, `zen6-coder`, `zen6-max`, `zen6`, `zen6-flash`, `hanzo/kai`, `enso-flash`).
  - `dev` is the v1 binary from `hanzoai/dev-v1`, superseded by `hanzo`; the driver moves when the hanzod/backend decision lands.
- **Canonical Hanzo Dev UI Chrome (Shared with `@hanzo/ui` & `@hanzo/gui`)**:
  - Top-left header renders mirrored `PanelLeftIcon` (exact mirror of `PanelRightIcon` on the far right), followed by `[Hanzo H-Icon] Dev` (without repeating `"Hanzo"`) and `←` `→` history buttons.
  - Draft hero headline renders `"Build what's next."` cleanly across web, desktop, and mobile (`DraftHeroHeadline.tsx`, `DraftHeroProjectHeading.tsx`, `NewTaskDraftScreen.tsx`), and Hanzo IAM / Cloud controls live in Settings (`⌘,`) & Command Palette (`⌘K`) rather than cluttering the bottom-left sidebar.
- **Unified Desktop, Mobile & Web IAM Shell (Clerk removed)**:
  - **One machine identity.** Signed in on a wide window, the bottom-left of the sidebar is the account (`SidebarAccount`: avatar, name, plan or `Admin` for SuperAdmin `owner == "admin"`); its menu holds account/org switching, Usage (`/usage`), Settings (`⌘,`), plans and billing on hanzo.ai, the phone-app QR, and sign out. Signed out it is the settings cog. The identity is the credential vault the CLI, hanzod, and the desktop app share (`<data_local_dir>/hanzo/credentials`; the active one in `<config_dir>/hanzo/config.toml` `[auth.active]`, which is a different directory on Linux and Windows), read by exactly one reader, `apps/server/src/provider/hanzoSharedIdentityNode.ts` over `packages/shared/src/hanzoSharedIdentity.ts`, and served, without refresh tokens, at `GET /v1/hanzo/identities`. Usage reads the same identities through `HostReadings.hanzoIdentities`; it parses no CLI file. **Live** is one predicate, `isSharedIdentityLive` (a usable token, or one the CLI can renew): every list shows only live identities, the active one is the CLI's named one when live and never another, and a machine with none is signed out. `POST /v1/hanzo/identities/{login,use,logout}` run `hanzo auth`, which owns the vault, its locks, refresh and revocation; Dev never writes the vault, never calls the IAM token endpoint and never spends a refresh token (a refresh is `hanzo auth token --as`, one at a time per identity in this process, the CLI's lock for the rest). A renewal the CLI answers with `signed out — sign in (owner/name): ...` ends that identity: it leaves the identities list and the usage rows (the active one never falls to another), and any other renewal failure keeps it listed with no token. Nothing caches an identity past a vault change: a sign-out in a terminal shows in Dev on the next read (the usage summary is keyed on who is signed in; the web asks the machine before it hands out a token, one read at a time). The web signs in only through the machine's CLI when the server serves one; the browser-only hosted session (`hanzo.dev.iam.vault.v1` in localStorage, an embedding app's `hanzo_iam_access_token`) is the one other token source, and it refreshes with a single flight per account and revokes (RFC 7009) on sign-out. A 401 for an identity is one sentence, `signed out — sign in` (`SIGNED_OUT`), with one action, the sign-in above (`SignedOut`; `Failed` in the Builder); never a status or the server's words. Skills always list: signed out or refused, the public catalogue (web composer `hanzoskills.com/search.json`, Builder `/.well-known/agent-skills/index.json`); signed in, the org's `GET /v1/tool/skills` as well. The web has one getter for a cloud call, `apps/web/src/cloud/cloudAuth.ts` (the machine identity, else the hosted session of an embedding app, `readWebAccessToken`). Client storage holds no tokens once the machine answers (`hanzo.dev.active-orgs.v1` keeps only the `X-Org-Id` choice). A signed-in desktop registers itself at `/v1/devices` unasked until the person unlinks it, with the machine identity the server already holds: the web sends no token to link. `CloudCliTokenManager` (Hanzo Link's own device-code/browser client and secret, used when no machine identity exists) is the one other credential store on the server. hanzod's ZAP identity socket replaces the file read when wired.
  - Shared OIDC PKCE (`S256`) + multi-account vault (`hanzo.dev.iam.vault.v1`) in `packages/shared/src/hanzoIamAuth.ts` supports the Hanzo, Lux, Zoo, and Pars issuers (`HANZO_IAM_BRANDS`). Hanzo sign-in starts at `https://hanzo.ai/login`; the issuer, token, userinfo, and JWKS come from OIDC discovery at `https://hanzo.ai/.well-known/openid-configuration` through `resolveIamEndpoints` (TTL-refreshed). Never hard-code an IAM host. Login and pay live on hanzo.ai. Deep-link callback parsing (`hanzo://` and `hanzodev://`), persistent `X-Org-Id` organization switching (`switchHanzoIamVaultOrg`, `buildHanzoApiHeaders`), subscription plan & credit meter (`Go $8/mo`, `Pro $15/mo`, `Team`, `Ultra $195/mo`, `billing.hanzo.ai`), and unified `?org=<orgId>` surface launchers (`hanzo.app`, `hanzo.bot`, `hanzo.team`, `platform.hanzo.ai`).
  - Desktop (`apps/desktop/src-tauri/src/{auth,backend,bridge,commands,snapshot,ssh,menu,main}.rs`) holds no IAM vault (the machine identity is the CLI's; `purge_legacy_iam_vault_file` drops an old plaintext `iam-vault.json`), registers `hanzo://`, `hanzodev://`, and `hanzo-dev://` deep-link handlers, supervises direct SSH port-forwarded remote environments (`ssh.rs`), captures native OS screen-region `SnapShot`s (`snapshot.rs`, `CmdOrCtrl+Shift+2`), checks/downloads GitHub release updates, manages `~/.local/bin/hanzo-dev-app` CLI installation without shadowing `~/.local/bin/dev`, and bundles standalone `.app`/`.dmg`/`.AppImage`/`.exe`/`.msi` installers via `apps/desktop/scripts/stage-tauri-resources.mjs` with zero Electron packages or CI remnants.
  - Web & Desktop UI (`apps/web/src/cloud/hanzoWebAuth.tsx`, `SidebarChrome.tsx`) exposes the Unified Account & Organization Control Center from the bottom-left sidebar pill, Command Palette, and the menu bar (`Account & Org`, `Plans & Usage`, `Surfaces & Access`, plus `Hanzo Link` and `Mobile clients`).
  - Mobile (`apps/mobile/src/features/cloud/hanzoMobileAuth.tsx`, `HanzoConnectProfilePage.tsx`, `App.tsx`) persists accounts and active `X-Org-Id` in `expo-secure-store`, handles `hanzo://` and `hanzodev://` OAuth callbacks, and renders the unified Org Switcher, Plan/Usage meter, ecosystem surface launchers, and registered servers.
- **Local AI (Zen 6 / Qwen3+ Only), Validator Node (`hanzod`) & Embedded Engine Manager**:
  - `packages/shared/src/localAi.ts` and `apps/web/src/components/local-ai/LocalAiManagerModal.tsx` (reachable via Settings `⌘,`, Command Palette `⌘K`, `⌥⌘L`, sidebar `Local AI` pill, and the menu bar) manage canonical **Zen 6** / `qwen3+` weights (`zen6-flash:0.6b`/`qwen3:0.6b`, `zen6-flash`/`qwen3:4b`, `zen6`/`qwen3:8b`, `zen6:14b`/`qwen3:14b`, `zen6-max`/`qwen3:30b-a3b`, `zen6-coder`/`qwen3-coder:30b`, `zen-vl`/`qwen3-vl:8b`, plus bare `zen` alias) with a strict `!/qwen2|zen[45]/i` guard, live probes for `Ollama` (`127.0.0.1:11434`), `Hanzo Engine` (hanzod `127.0.0.1:3690/v1/engine`), and `hanzod` validator RPC/mesh (`127.0.0.1:9630` `/v1/health` + `/ext/bc/C/rpc` `eth_blockNumber`, `:9631` staking), plus LAN inference discovery (`apps/desktop/src-tauri/src/{commands,bridge}.rs`).
- **Voice `Fn` Gestures, Visible Stop Control, Voice-to-Action Review & Mic Lease**:
  - `packages/client-runtime/src/voice-input/{fnVoiceController,micLease}.ts` provides `Hold Fn` push-to-talk, `Double-tap Fn` hands-free toggle, `⇧⌘M` / `Ctrl+Shift+M` voice toggle, and `BroadcastChannel('hanzo-mic-lease')` + `localStorage` cross-window microphone preemption, wired into `apps/web/src/speech/` and `apps/mobile/src/features/voice-input/`.
  - `apps/web/src/components/chat/ComposerSpeechButton.tsx` and `VoiceActionReviewCard.tsx` provide an always-visible composer mic trigger, a high-contrast destructive **Stop** button while listening, and structured Voice-to-Action review/correction cards for mutating commands (`assign ... to ...`, `move ... to ...`, `switch org to ...`).
  - `apps/desktop/src-tauri/src/{main,menu,bridge}.rs` registers global `⇧⌘I` (`CommandOrControl+Shift+I` New Thread) and `⇧⌘J` (`CommandOrControl+Shift+J` Spotlight / Command Palette), safe macOS `Reopen` window restoration, and in-app `⌘K`, `⌘N` / `⇧⌘O`, `⌘B`, `⇧⌘M`, `⌘,`, `⌘/`, and `⌥⌘L`.
- **UI conventions**:
  - Context menus (thread rows and other content) are in-app only; native context menus are deleted. The macOS menu bar (`menu.rs`: App/File/Edit/View/Window, shortcuts) stays as the system menu bar.
  - One-line thread rows are the default. One composer chip covers project plus workspace. The model picker has a decision-model filter.
  - Typeface is Zen (`@hanzo/font`). The Dev icon is `</>`. Copy says "Done", never "Settled".
  - Usage module: `packages/usage` (`@hanzo/dev-usage`), derived from CodexBar (MIT, notice in `NOTICE`).
  - Menu bar: one native SwiftUI helper (`apps/desktop/menubar`, `HanzoMenubar.app`), bundled into the app and started by `src-tauri/src/menubar.rs` with `HANZO_DEV_URL`/`HANZO_DEV_TOKEN`. It reads `/v1/usage`, `/v1/usage/tray` (alerts) and `/v1/usage/settings` (`showInMenuBar`), prints one action per line on stdout (`show`, `chat.new`, `open-usage`, `open-account`, `quit`), and exits when its stdin closes. There is no Tauri tray. A tile is one snapshot (provider + account); Hanzo's comes first. Build with `apps/desktop/menubar/build.sh <dir>`; `stage-tauri-resources.mjs` runs it on macOS.
- **Native + Web + Server Analytics & Journey Tracking (`hanzoAnalytics`)**:
  - `packages/shared/src/hanzoAnalytics.ts` implements normalized Hanzo Analytics (`/v1/event` & Enhanced Ecommerce schema: `page_view`, `app_launched`, `desktop_app_launched`, `global_shortcut_triggered`, `deep_link_received`, `login`, `org_switched`, `begin_checkout`, `purchase`, `voice_dictation_toggled`, `voice_action_reviewed`, `local_ai_opened`, `surface_handoff`) with deterministic `event_id` deduplication for `order_id`/`transaction_id`, daily `session_id` rotation, `utm_*` extraction, sensitive query scrubbing, and `X-Org-Id` context.
  - `apps/server/src/analyticsHub.ts` and `apps/server/src/http.ts` expose `POST /_/beacon`, `POST /api/analytics/event`, and `GET /api/analytics/recent` (100-event ring buffer + non-blocking cloud forwarder), proxied in single-origin dev via `packages/shared/src/devProxy.ts` and exposed on `window.hanzo.track(...)` via `apps/web/src/analytics/hanzoWebAnalytics.ts`.
- **Canonical iOS & Android Remote Control (`apps/mobile`)**:
  - `apps/mobile` (`@hanzo/dev-mobile`, bundle ID `ai.hanzo.dev`, symlinked at `/Users/z/work/hanzo/mobile`) is the unified iOS & Android remote control app across Hanzo Relay (`https://relay.dev.hanzo.ai`), LAN/QR pairing, Tailscale, SSH, and cross-machine linked environments (`linkedEnvironmentsEnabled: true`, `enableDeviceSupport: true`, `enableAgentDeviceAccess: true`).
