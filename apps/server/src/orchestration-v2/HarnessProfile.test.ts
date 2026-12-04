import * as NodeCrypto from "@effect/platform-node/NodeCrypto";
import * as NodeServices from "@effect/platform-node/NodeServices";
import { assert, describe, it } from "@effect/vitest";
import {
  CodexSettings,
  CommandId,
  DEFAULT_HARNESS_PROFILE,
  HANZO_DRIVER_KIND,
  HANZO_GEN_DRIVER_KIND,
  HANZO_HARNESS_PROFILE_ENV,
  ProjectId,
  ProviderDriverKind,
  ProviderInstanceId,
  ProviderSessionId,
  ThreadId,
  type HarnessProfile,
  type ModelSelection,
  type OrchestrationV2AppThread,
  type RuntimeMode,
} from "@hanzodev/contracts";
import { resolveSelfInvocation } from "@hanzodev/shared/nodeRuntime";
import * as AcpAdapter from "@hanzodev/provider-acp/server/adapter";
import * as IdAllocator from "@hanzodev/provider-core/server/IdAllocator";
import * as McpProviderSessions from "@hanzodev/provider-core/server/McpProviderSessions";
import * as ProviderAdapter from "@hanzodev/provider-core/server/ProviderAdapter";
import * as ProviderEventLoggers from "@hanzodev/provider-core/server/ProviderEventLoggers";
import { knownProviderFailureMessage } from "@hanzodev/provider-core/server/failure";
import * as TestProviderHost from "@hanzodev/provider-testing/TestProviderHost";
import type * as CodexClient from "effect-codex-app-server/client";
import * as DateTime from "effect/DateTime";
import * as Deferred from "effect/Deferred";
import * as Digest from "effect/crypto/Digest";
import * as Effect from "effect/Effect";
import * as Exit from "effect/Exit";
import * as FileSystem from "effect/FileSystem";
import * as Layer from "effect/Layer";
import * as Schema from "effect/Schema";
import * as Stream from "effect/Stream";
import * as ChildProcessSpawner from "effect/process/ChildProcessSpawner";

import * as ServerConfig from "../config.ts";
import * as PortScanner from "../preview/PortScanner.ts";
import { HANZO_GEN_PROFILE_ENV } from "../provider/codexLaunchArgs.ts";
import * as CodexAdapterV2 from "./Adapters/CodexAdapterV2.ts";
import * as ProjectionStore from "./ProjectionStore.ts";
import { decideProviderSessionTransition } from "./ProviderSessionTransitionPolicy.ts";
import * as RuntimePolicy from "./RuntimePolicy.ts";
import * as SqlitePersistence from "../persistence/Sqlite.ts";

const DEFAULT_CODEX_SETTINGS = Schema.decodeSync(CodexSettings)({});

const makeStubCodexClient = (options: {
  readonly initializeResponse?: Record<string, unknown>;
  readonly threadStartResponse?: Record<string, unknown>;
  readonly threadResumeResponse?: Record<string, unknown>;
  readonly recordedRequests?: Array<{ readonly method: string; readonly params: unknown }>;
  readonly onUnknownNotificationRegistered?: (
    handler: (method: string, params: unknown) => Effect.Effect<void, never>,
  ) => void;
}): CodexClient.CodexAppServerClient["Service"] => {
  const termination = Deferred.makeUnsafe<never, never>();
  return {
    raw: {
      notifications: Stream.empty,
      requests: Stream.empty,
      request: (method, params) => {
        options.recordedRequests?.push({ method, params });
        if (method === "thread/resume") {
          return Effect.succeed(
            options.threadResumeResponse ?? {
              thread: { id: "native-thread-1", createdAt: 1_700_000_000, updatedAt: 1_700_000_010 },
            },
          );
        }
        return Effect.succeed({});
      },
      notify: () => Effect.void,
      respond: () => Effect.void,
      respondError: () => Effect.void,
    },
    awaitTermination: Deferred.await(termination),
    request: (method, params) => {
      options.recordedRequests?.push({ method, params });
      if (method === "initialize") {
        return Effect.succeed({
          userAgent: "hanzo-gen/1.0.0",
          ...options.initializeResponse,
        } as never);
      }
      if (method === "thread/start") {
        return Effect.succeed({
          thread: { id: "native-thread-1", createdAt: 1_700_000_000, updatedAt: 1_700_000_000 },
          ...options.threadStartResponse,
        } as never);
      }
      return Effect.succeed({} as never);
    },
    notify: () => Effect.void,
    handleServerRequest: () => Effect.void,
    handleServerNotification: () => Effect.void,
    handleUnknownServerRequest: () => Effect.void,
    handleUnknownServerNotification: (handler) => {
      options.onUnknownNotificationRegistered?.((method, params) =>
        handler(method, params).pipe(Effect.ignore),
      );
      return Effect.void;
    },
  };
};

const makeCodexAdapterForTest = (input: {
  readonly driver: ProviderDriverKind;
  readonly clientFactory: CodexAdapterV2.CodexAppServerClientFactoryShape;
  readonly compatibility?: CodexAdapterV2.CodexAdapterV2Options["compatibility"];
  readonly hanzodHarnessZap?: CodexAdapterV2.CodexAdapterV2Options["hanzodHarnessZap"];
}) =>
  Effect.gen(function* () {
    const digest = yield* Digest.Digest;
    const fileSystem = yield* FileSystem.FileSystem;
    const idAllocator = yield* IdAllocator.IdAllocatorV2;
    const serverConfig = yield* ServerConfig.ServerConfig;
    return yield* CodexAdapterV2.makeCodexAdapterV2({
      instanceId: ProviderInstanceId.make(input.driver),
      driver: input.driver,
      settings: DEFAULT_CODEX_SETTINGS,
      environment: {},
      clientFactory: input.clientFactory,
      ...(input.compatibility === undefined ? {} : { compatibility: input.compatibility }),
      ...(input.hanzodHarnessZap === undefined ? {} : { hanzodHarnessZap: input.hanzodHarnessZap }),
      digest,
      fileSystem,
      idAllocator,
      serverConfig,
    });
  });

const codexTestDeps = Layer.mergeAll(
  NodeServices.layer,
  NodeCrypto.layer,
  IdAllocator.layer,
  McpProviderSessions.layer,
  ServerConfig.layerTest(process.cwd(), { prefix: "harness-profile-test-" }).pipe(
    Layer.provide(NodeServices.layer),
  ),
);

describe("Dev control plane effective minimal harness profile (hanzoai/dev#137)", () => {
  it.effect(
    "propagates --profile and HANZO_GEN_PROFILE on native hanzo-gen/hanzod launch and omits them for external codex",
    () =>
      Effect.gen(function* () {
        const spawned: Array<{
          readonly command: string;
          readonly args: ReadonlyArray<string>;
          readonly env: Record<string, string | undefined>;
        }> = [];
        const fakeSpawner = Layer.succeed(ChildProcessSpawner.ChildProcessSpawner, {
          spawn: (cmd: unknown) => {
            const c = cmd as {
              readonly command?: string;
              readonly args?: ReadonlyArray<string>;
              readonly options?: { readonly env?: Record<string, string | undefined> };
            };
            spawned.push({
              command: c.command ?? "",
              args: c.args ?? [],
              env: c.options?.env ?? {},
            });
            return Effect.fail(new Error("stop-after-capture") as never);
          },
          exitCode: () => Effect.succeed(ChildProcessSpawner.ExitCode(0)),
          lines: () => Effect.succeed([]),
          streamLines: () => Stream.empty,
          streamString: () => Stream.empty,
          string: () => Effect.succeed(""),
        } as unknown as ChildProcessSpawner.ChildProcessSpawner["Service"]);

        const factoryLayer = CodexAdapterV2.layerAppServerClientFactory.pipe(
          Layer.provide(fakeSpawner),
          Layer.provide(PortScanner.layerTest),
          Layer.provide(
            Layer.succeed(
              ProviderEventLoggers.ProviderEventLoggers,
              ProviderEventLoggers.NoOpProviderEventLoggers,
            ),
          ),
        );

        const factory = yield* Effect.service(CodexAdapterV2.CodexAppServerClientFactory).pipe(
          Effect.provide(factoryLayer),
        );

        const openOnce = (
          driver: ProviderDriverKind,
          binaryPath: string,
          harnessProfile?: HarnessProfile,
        ) =>
          Effect.scoped(
            factory
              .open({
                instanceId: ProviderInstanceId.make(driver),
                driver,
                threadId: ThreadId.make("thread:launch"),
                providerSessionId: ProviderSessionId.make(
                  `session:${driver}:${harnessProfile ?? "default"}`,
                ),
                runtimePolicy: ProviderAdapter.ProviderAdapterV2RuntimePolicy.make({
                  runtimeMode: "auto-accept-edits",
                  interactionMode: "default",
                  ...(harnessProfile === undefined ? {} : { harnessProfile }),
                  cwd: process.cwd(),
                }),
                settings: { ...DEFAULT_CODEX_SETTINGS, binaryPath },
                environment: {},
              })
              .pipe(Effect.exit),
          );

        yield* openOnce(HANZO_GEN_DRIVER_KIND, "/usr/local/bin/hanzo-gen", "minimal");
        yield* openOnce(HANZO_DRIVER_KIND, "/usr/local/bin/hanzod");
        yield* openOnce(CodexAdapterV2.CODEX_DRIVER_KIND, "/usr/local/bin/codex");

        assert.equal(spawned.length, 3);
        // Native hanzo-gen with explicit minimal
        assert.include(spawned[0]!.args, "serve");
        assert.include(spawned[0]!.args, "--profile");
        assert.equal(spawned[0]!.args[spawned[0]!.args.indexOf("--profile") + 1], "minimal");
        assert.equal(spawned[0]!.env[HANZO_GEN_PROFILE_ENV], "minimal");
        assert.equal(spawned[0]!.env[HANZO_HARNESS_PROFILE_ENV], "minimal");

        // Native hanzo default stays structured
        assert.include(spawned[1]!.args, "serve");
        assert.equal(
          spawned[1]!.args[spawned[1]!.args.indexOf("--profile") + 1],
          DEFAULT_HARNESS_PROFILE,
        );
        assert.equal(spawned[1]!.env[HANZO_GEN_PROFILE_ENV], DEFAULT_HARNESS_PROFILE);
        assert.equal(spawned[1]!.env[HANZO_HARNESS_PROFILE_ENV], DEFAULT_HARNESS_PROFILE);

        // External codex does not receive HANZO_GEN_PROFILE or --profile
        assert.include(spawned[2]!.args, "app-server");
        assert.notInclude(spawned[2]!.args, "--profile");
        assert.isUndefined(spawned[2]!.env[HANZO_GEN_PROFILE_ENV]);
        assert.isUndefined(spawned[2]!.env[HANZO_HARNESS_PROFILE_ENV]);
      }),
  );

  it.effect(
    "propagates harnessProfile on native thread/start & thread/resume and emits verified-minimal HarnessProfileStatus",
    () =>
      Effect.scoped(
        Effect.gen(function* () {
          const recordedRequests: Array<{ readonly method: string; readonly params: unknown }> = [];
          let emitUnknown:
            | ((method: string, params: unknown) => Effect.Effect<void, never>)
            | undefined;
          const client = makeStubCodexClient({
            recordedRequests,
            threadStartResponse: {
              harness_status: {
                requested_profile: "minimal",
                effective_profile: "minimal",
                model_facing_tool_count: 1,
                tool_names: ["shell"],
                tool_schema_bytes: 280,
                verified_minimal: true,
                verification_status: "verified-minimal",
                provider: "hanzo-gen",
                sandbox_mode: "workspace-write",
                fallback_reason: null,
              },
            },
            threadResumeResponse: {
              thread: { id: "native-thread-1", createdAt: 1_700_000_000, updatedAt: 1_700_000_020 },
              harnessStatus: {
                requestedProfile: "minimal",
                effectiveProfile: "minimal",
                modelFacingToolCount: 1,
                toolNames: ["shell"],
                toolSchemaBytes: 280,
                verifiedMinimal: true,
                verificationStatus: "verified-minimal",
                provider: "hanzo-gen",
                sandboxMode: "workspace-write",
                fallbackReason: null,
              },
            },
            onUnknownNotificationRegistered: (handler) => {
              emitUnknown = handler;
            },
          });

          const adapter = yield* makeCodexAdapterForTest({
            driver: HANZO_GEN_DRIVER_KIND,
            clientFactory: { open: () => Effect.succeed(client) },
          });

          const modelSelection: ModelSelection = {
            instanceId: ProviderInstanceId.make("hanzoGen"),
            model: "zen5",
          };
          const minimalPolicy = ProviderAdapter.ProviderAdapterV2RuntimePolicy.make({
            runtimeMode: "auto-accept-edits",
            interactionMode: "default",
            harnessProfile: "minimal",
            cwd: process.cwd(),
          });

          const session = yield* adapter.openSession({
            threadId: ThreadId.make("thread:hanzo-minimal"),
            providerSessionId: ProviderSessionId.make("session:hanzo-minimal"),
            modelSelection,
            runtimePolicy: minimalPolicy,
          });

          // Before runtime proves 1-tool manifest, never prematurely claim verified-minimal.
          assert.equal(session.providerSession.harnessStatus?.verifiedMinimal, false);

          const providerThread = yield* session.ensureThread({
            threadId: ThreadId.make("thread:hanzo-minimal"),
            modelSelection,
            runtimePolicy: minimalPolicy,
          });

          // Verify harness_profile reached thread/start
          const startReq = recordedRequests.find((req) => req.method === "thread/start");
          assert.equal(
            (startReq?.params as { readonly config?: Record<string, unknown> })?.config
              ?.harness_profile,
            "minimal",
          );

          // Verify effective verified-minimal status propagated into session state
          assert.deepEqual(session.providerSession.harnessStatus, {
            requestedProfile: "minimal",
            effectiveProfile: "minimal",
            modelFacingToolCount: 1,
            toolNames: ["shell"],
            toolSchemaBytes: 280,
            verifiedMinimal: true,
            verificationStatus: "verified-minimal",
            provider: "hanzo-gen",
            sandboxMode: "workspace-write",
            fallbackReason: null,
          });

          // Verify session resume also passes harness_profile and preserves verified-minimal status
          yield* session.resumeThread({
            providerThread,
            threadId: ThreadId.make("thread:hanzo-minimal"),
            modelSelection,
            runtimePolicy: minimalPolicy,
          });
          const resumeReq = recordedRequests.find((req) => req.method === "thread/resume");
          assert.equal(
            (resumeReq?.params as { readonly config?: Record<string, unknown> })?.config
              ?.harness_profile,
            "minimal",
          );
          assert.equal(session.providerSession.harnessStatus?.verifiedMinimal, true);

          // Runtime notification also updates session status dynamically
          assert.isDefined(emitUnknown);
          yield* emitUnknown!("harness/status/updated", {
            requested_profile: "minimal",
            effective_profile: "minimal",
            model_facing_tool_count: 1,
            tool_names: ["bash"],
            tool_schema_bytes: 292,
            verified_minimal: true,
            verification_status: "verified-minimal",
            sandbox_mode: "workspace-write",
          });
          assert.deepEqual(session.providerSession.harnessStatus?.toolNames, ["bash"]);
          assert.equal(session.providerSession.harnessStatus?.toolSchemaBytes, 292);
        }).pipe(Effect.provide(codexTestDeps)),
      ),
  );

  it.effect(
    "fails closed when native runtime cannot prove modelFacingToolCount === 1 for explicit minimal request",
    () =>
      Effect.scoped(
        Effect.gen(function* () {
          const client = makeStubCodexClient({
            threadStartResponse: {
              harness_status: {
                requested_profile: "minimal",
                effective_profile: "structured",
                model_facing_tool_count: 6,
                tool_names: ["shell", "read", "edit", "grep", "glob", "web"],
                tool_schema_bytes: 4096,
                verified_minimal: false,
                verification_status: "structured",
                fallback_reason: "runtime fell back to structured toolset",
              },
            },
          });
          const adapter = yield* makeCodexAdapterForTest({
            driver: HANZO_GEN_DRIVER_KIND,
            clientFactory: { open: () => Effect.succeed(client) },
          });
          const modelSelection: ModelSelection = {
            instanceId: ProviderInstanceId.make("hanzoGen"),
            model: "zen5",
          };
          const minimalPolicy = ProviderAdapter.ProviderAdapterV2RuntimePolicy.make({
            runtimeMode: "auto-accept-edits",
            interactionMode: "default",
            harnessProfile: "minimal",
            cwd: process.cwd(),
          });
          const session = yield* adapter.openSession({
            threadId: ThreadId.make("thread:hanzo-fallback"),
            providerSessionId: ProviderSessionId.make("session:hanzo-fallback"),
            modelSelection,
            runtimePolicy: minimalPolicy,
          });
          const exit = yield* session
            .ensureThread({
              threadId: ThreadId.make("thread:hanzo-fallback"),
              modelSelection,
              runtimePolicy: minimalPolicy,
            })
            .pipe(Effect.exit);

          assert.isTrue(Exit.isFailure(exit));
          const err = exit._tag === "Failure" ? exit.cause.reasons[0] : undefined;
          assert.equal(err?._tag, "Fail");
          const failValue = err?._tag === "Fail" ? err.error : undefined;
          assert.isTrue(ProviderAdapter.isProviderAdapterHarnessProfileUnsupportedError(failValue));
          assert.include(knownProviderFailureMessage(failValue) ?? "", "structured toolset");
        }).pipe(Effect.provide(codexTestDeps)),
      ),
  );

  it.effect(
    "fails closed on explicit minimal for external Codex provider and classifies structured as external-unverified even with empty MCP",
    () =>
      Effect.scoped(
        Effect.gen(function* () {
          let openCalls = 0;
          const adapter = yield* makeCodexAdapterForTest({
            driver: CodexAdapterV2.CODEX_DRIVER_KIND,
            clientFactory: {
              open: () => {
                openCalls += 1;
                return Effect.succeed(makeStubCodexClient({}));
              },
            },
          });

          const modelSelection: ModelSelection = {
            instanceId: CodexAdapterV2.CODEX_DEFAULT_INSTANCE_ID,
            model: "gpt-5.4",
          };

          // Explicit minimal MUST reject before spawning any process
          const minimalExit = yield* adapter
            .openSession({
              threadId: ThreadId.make("thread:codex-minimal"),
              providerSessionId: ProviderSessionId.make("session:codex-minimal"),
              modelSelection,
              runtimePolicy: ProviderAdapter.ProviderAdapterV2RuntimePolicy.make({
                runtimeMode: "auto-accept-edits",
                interactionMode: "default",
                harnessProfile: "minimal",
                cwd: process.cwd(),
              }),
            })
            .pipe(Effect.exit);

          assert.isTrue(Exit.isFailure(minimalExit));
          assert.equal(openCalls, 0);
          const reason = minimalExit._tag === "Failure" ? minimalExit.cause.reasons[0] : undefined;
          const error = reason?._tag === "Fail" ? reason.error : undefined;
          assert.isTrue(ProviderAdapter.isProviderAdapterHarnessProfileUnsupportedError(error));
          if (ProviderAdapter.isProviderAdapterHarnessProfileUnsupportedError(error)) {
            assert.equal(error.verificationStatus, "external-unverified");
            assert.equal(error.requestedProfile, "minimal");
          }

          // Structured on external Codex with empty MCP sessions MUST still report external-unverified
          const structuredSession = yield* adapter.openSession({
            threadId: ThreadId.make("thread:codex-structured"),
            providerSessionId: ProviderSessionId.make("session:codex-structured"),
            modelSelection,
            runtimePolicy: ProviderAdapter.ProviderAdapterV2RuntimePolicy.make({
              runtimeMode: "auto-accept-edits",
              interactionMode: "default",
              harnessProfile: "structured",
              cwd: process.cwd(),
            }),
          });
          assert.equal(openCalls, 1);
          assert.deepEqual(structuredSession.providerSession.harnessStatus, {
            requestedProfile: "structured",
            effectiveProfile: "structured",
            modelFacingToolCount: null,
            toolNames: [],
            toolSchemaBytes: null,
            verifiedMinimal: false,
            verificationStatus: "external-unverified",
            provider: "codex",
            sandboxMode: "workspace-write",
          });
        }).pipe(Effect.provide(codexTestDeps)),
      ),
  );

  it.effect(
    "fails closed on explicit minimal for external ACP providers and reports external-unverified even when MCP servers are empty",
    () =>
      Effect.scoped(
        Effect.gen(function* () {
          let runtimeCalls = 0;
          const acpDriver = ProviderDriverKind.make("acpRegistry");
          const fakeRuntime = {
            start: () =>
              Effect.succeed({
                initializeResult: { protocolVersion: 1 },
                sessionId: "acp-session-1",
                mcpServers: [],
                sessionSetupResult: { configOptions: [], models: null, modes: null },
              }),
            initialize: () => Effect.succeed({ protocolVersion: 1 }),
            getEvents: () => Stream.empty,
            drainEvents: Effect.void,
            getModeState: Effect.undefined,
            getConfigOptions: Effect.succeed([]),
            configOptionChanges: Stream.empty,
            prompt: () => Effect.succeed({ stopReason: "end_turn" }),
            cancel: () => Effect.void,
            close: () => Effect.void,
            closeTransport: () => Effect.succeed(false),
            updates: Stream.empty,
            handleRequestPermission: () => Effect.void,
            handleElicitation: () => Effect.void,
            handleElicitationComplete: () => Effect.void,
            handleMcpConnect: () => Effect.void,
            handleMcpMessage: () => Effect.void,
            handleMcpDisconnect: () => Effect.void,
            handleMcpNotification: () => Effect.void,
            handleReadTextFile: () => Effect.void,
            handleWriteTextFile: () => Effect.void,
            handleCreateTerminal: () => Effect.void,
            handleTerminalOutput: () => Effect.void,
            handleTerminalWaitForExit: () => Effect.void,
            handleTerminalKill: () => Effect.void,
            handleTerminalRelease: () => Effect.void,
            handleSessionUpdate: () => Effect.void,
            handleUnknownExtRequest: () => Effect.void,
            handleUnknownExtNotification: () => Effect.void,
            handleExtRequest: () => Effect.void,
            handleExtNotification: () => Effect.void,
          };

          const adapter = yield* AcpAdapter.makeAcpAdapterV2({
            instanceId: ProviderInstanceId.make("acpRegistry"),
            selfInvocation: yield* resolveSelfInvocation(),
            flavor: {
              driver: acpDriver,
              capabilities: AcpAdapter.AcpProviderCapabilitiesV2,
              makeRuntime: () => {
                runtimeCalls += 1;
                return Effect.succeed(fakeRuntime as never);
              },
            },
          });

          const modelSelection: ModelSelection = {
            instanceId: ProviderInstanceId.make("acpRegistry"),
            model: "default",
          };

          const minimalExit = yield* adapter
            .openSession({
              threadId: ThreadId.make("thread:acp-minimal"),
              providerSessionId: ProviderSessionId.make("session:acp-minimal"),
              modelSelection,
              runtimePolicy: ProviderAdapter.ProviderAdapterV2RuntimePolicy.make({
                runtimeMode: "approval-required",
                interactionMode: "default",
                harnessProfile: "minimal",
                cwd: process.cwd(),
              }),
            })
            .pipe(Effect.exit);

          assert.isTrue(Exit.isFailure(minimalExit));
          assert.equal(runtimeCalls, 0);
          const reason = minimalExit._tag === "Failure" ? minimalExit.cause.reasons[0] : undefined;
          const error = reason?._tag === "Fail" ? reason.error : undefined;
          assert.isTrue(ProviderAdapter.isProviderAdapterHarnessProfileUnsupportedError(error));
          if (ProviderAdapter.isProviderAdapterHarnessProfileUnsupportedError(error)) {
            assert.equal(error.verificationStatus, "external-unverified");
            assert.equal(error.driver, acpDriver);
          }

          // Structured ACP session with zero MCP servers MUST still report external-unverified
          const structuredSession = yield* adapter.openSession({
            threadId: ThreadId.make("thread:acp-structured"),
            providerSessionId: ProviderSessionId.make("session:acp-structured"),
            modelSelection,
            runtimePolicy: ProviderAdapter.ProviderAdapterV2RuntimePolicy.make({
              runtimeMode: "approval-required",
              interactionMode: "default",
              harnessProfile: "structured",
              cwd: process.cwd(),
            }),
          });
          assert.equal(runtimeCalls, 1);
          assert.deepEqual(structuredSession.providerSession.harnessStatus, {
            requestedProfile: "structured",
            effectiveProfile: "structured",
            modelFacingToolCount: null,
            toolNames: [],
            toolSchemaBytes: null,
            verifiedMinimal: false,
            verificationStatus: "external-unverified",
            provider: "acpRegistry",
            sandboxMode: "approval-required",
          });
        }).pipe(
          Effect.provide(
            Layer.mergeAll(
              TestProviderHost.layer().pipe(
                Layer.provide(Layer.mergeAll(NodeServices.layer, NodeCrypto.layer)),
              ),
              NodeServices.layer,
              NodeCrypto.layer,
              IdAllocator.layer,
              McpProviderSessions.layer,
            ),
          ),
        ),
      ),
  );

  it.effect(
    "preserves approvalPolicy and sandboxPolicy completely unchanged across minimal, adaptive, and structured profiles",
    () =>
      Effect.gen(function* () {
        const modes: ReadonlyArray<RuntimeMode> = [
          "approval-required",
          "auto-accept-edits",
          "auto",
          "full-access",
        ];
        const modelSelection: ModelSelection = {
          instanceId: ProviderInstanceId.make("hanzoGen"),
          model: "zen5",
        };
        for (const runtimeMode of modes) {
          const baseline = yield* CodexAdapterV2.buildCodexTurnStartParams({
            nativeThreadId: "native-1",
            codexInput: [{ type: "text", text: "check" }],
            modelSelection,
            runtimePolicy: ProviderAdapter.ProviderAdapterV2RuntimePolicy.make({
              runtimeMode,
              interactionMode: "default",
              harnessProfile: "structured",
              cwd: process.cwd(),
            }),
          });
          for (const profile of ["minimal", "adaptive"] as const) {
            const candidate = yield* CodexAdapterV2.buildCodexTurnStartParams({
              nativeThreadId: "native-1",
              codexInput: [{ type: "text", text: "check" }],
              modelSelection,
              runtimePolicy: ProviderAdapter.ProviderAdapterV2RuntimePolicy.make({
                runtimeMode,
                interactionMode: "default",
                harnessProfile: profile,
                cwd: process.cwd(),
              }),
            });
            assert.deepEqual(candidate.approvalPolicy, baseline.approvalPolicy);
            assert.deepEqual(candidate.approvalsReviewer, baseline.approvalsReviewer);
            assert.deepEqual(candidate.sandboxPolicy, baseline.sandboxPolicy);
          }
        }
      }),
  );

  it.effect(
    "persists harnessProfile & harnessStatus across ProjectionStore restore, isolates pooled session ids, and triggers restart_and_resume on profile switch",
    () =>
      Effect.gen(function* () {
        const now = yield* DateTime.now;
        const threadId = ThreadId.make("thread:restore-harness");
        const instanceId = ProviderInstanceId.make("hanzoGen");
        const modelSelection: ModelSelection = { instanceId, model: "zen5" };

        // Pooled session ids stay isolated per non-default profile while preserving structured id
        const defaultSessionId = IdAllocator.derive.providerSession({
          providerInstanceId: instanceId,
        });
        const structuredSessionId = IdAllocator.derive.providerSession({
          providerInstanceId: instanceId,
          harnessProfile: "structured",
        });
        const minimalSessionId = IdAllocator.derive.providerSession({
          providerInstanceId: instanceId,
          harnessProfile: "minimal",
        });
        assert.equal(defaultSessionId, structuredSessionId);
        assert.notEqual(minimalSessionId, structuredSessionId);

        // Transition policy restarts runtime when switching harnessProfile
        const baseState = {
          driver: HANZO_GEN_DRIVER_KIND,
          continuationIdentity: { driverKind: HANZO_GEN_DRIVER_KIND, continuationKey: "default" },
          modelSelection,
          runtimeMode: "auto-accept-edits" as const,
          interactionMode: "default" as const,
          workspace: "/repo",
        };
        assert.deepEqual(
          decideProviderSessionTransition({
            current: { ...baseState, harnessProfile: "structured" },
            target: { ...baseState, harnessProfile: "minimal", available: true },
          }),
          { type: "restart_and_resume" },
        );
        assert.deepEqual(
          decideProviderSessionTransition({
            current: { ...baseState, harnessProfile: "minimal" },
            target: { ...baseState, harnessProfile: "minimal", available: true },
          }),
          { type: "reuse" },
        );

        // ProjectionStore round-trip persistence (simulates restart / restore)
        const store = yield* ProjectionStore.ProjectionStoreV2;
        const thread: OrchestrationV2AppThread = {
          createdBy: "user",
          creationSource: "web",
          id: threadId,
          projectId: ProjectId.make("project:1"),
          title: "Minimal harness thread",
          providerInstanceId: instanceId,
          modelSelection,
          runtimeMode: "auto-accept-edits",
          interactionMode: "default",
          harnessProfile: "minimal",
          branch: null,
          worktreePath: "/repo",
          activeProviderThreadId: null,
          lineage: { parentThreadId: null, relationshipToParent: null, rootThreadId: threadId },
          forkedFrom: null,
          createdAt: now,
          updatedAt: now,
          archivedAt: null,
          settledOverride: null,
          settledAt: null,
          lastVisitedAt: null,
          deletedAt: null,
        };

        const allocator = yield* IdAllocator.IdAllocatorV2;
        yield* store.apply({
          id: yield* allocator.allocate.event({
            threadId,
            commandId: CommandId.make("cmd:create"),
          }),
          occurredAt: now,
          threadId,
          providerInstanceId: instanceId,
          type: "thread.created",
          payload: thread,
        });

        const harnessStatus = {
          requestedProfile: "minimal" as const,
          effectiveProfile: "minimal" as const,
          modelFacingToolCount: 1,
          toolNames: ["shell"],
          toolSchemaBytes: 240,
          verifiedMinimal: true,
          verificationStatus: "verified-minimal" as const,
          provider: "hanzoGen",
          sandboxMode: "workspace-write",
          fallbackReason: null,
        };
        yield* store.apply({
          id: yield* allocator.allocate.event({
            threadId,
            commandId: CommandId.make("cmd:session-attach"),
          }),
          occurredAt: now,
          threadId,
          providerInstanceId: instanceId,
          type: "provider-session.attached",
          payload: {
            id: minimalSessionId,
            driver: HANZO_GEN_DRIVER_KIND,
            providerInstanceId: instanceId,
            status: "ready",
            cwd: "/repo",
            model: "zen5",
            capabilities: CodexAdapterV2.CodexProviderCapabilitiesV2,
            harnessProfile: "minimal",
            harnessStatus: {
              ...harnessStatus,
              modelFacingToolCount: null,
              toolNames: [],
              toolSchemaBytes: null,
              verifiedMinimal: false,
              verificationStatus: "external-unverified",
            },
            extensionStatuses: [],
            createdAt: now,
            updatedAt: now,
            lastError: null,
          },
        });
        yield* store.apply({
          id: yield* allocator.allocate.event({
            threadId,
            commandId: CommandId.make("cmd:session-update"),
          }),
          occurredAt: now,
          threadId,
          providerInstanceId: instanceId,
          type: "provider-session.updated",
          payload: {
            id: minimalSessionId,
            driver: HANZO_GEN_DRIVER_KIND,
            providerInstanceId: instanceId,
            status: "ready",
            cwd: "/repo",
            model: "zen5",
            capabilities: CodexAdapterV2.CodexProviderCapabilitiesV2,
            harnessProfile: "minimal",
            harnessStatus,
            extensionStatuses: [],
            createdAt: now,
            updatedAt: now,
            lastError: null,
          },
        });

        const restored = yield* store.getThreadProjection(threadId);
        assert.isNotNull(restored);
        assert.equal(restored?.thread.harnessProfile, "minimal");
        assert.deepEqual(restored?.providerSessions[0]?.harnessStatus, harnessStatus);

        // RuntimePolicy resolves the restored thread's harnessProfile
        const policyService = yield* RuntimePolicy.RuntimePolicyV2;
        const resolvedPolicy = yield* policyService.resolve({
          thread: restored!.thread,
          modelSelection,
        });
        assert.equal(resolvedPolicy.harnessProfile, "minimal");
      }).pipe(
        Effect.provide(
          Layer.mergeAll(
            ProjectionStore.layer.pipe(
              Layer.provide(SqlitePersistence.layerMemory.pipe(Layer.provide(NodeServices.layer))),
            ),
            RuntimePolicy.layer,
            IdAllocator.layer,
          ),
        ),
      ),
  );

  it.effect(
    "negotiates native Hanzo Gen HarnessProfile over ZAP with hanzod and fails closed when ZAP rejects minimal",
    () =>
      Effect.scoped(
        Effect.gen(function* () {
          let openCalls = 0;
          const verifiedZapAdapter = yield* makeCodexAdapterForTest({
            driver: HANZO_GEN_DRIVER_KIND,
            clientFactory: {
              open: () => {
                openCalls += 1;
                return Effect.succeed(makeStubCodexClient({}));
              },
            },
            hanzodHarnessZap: {
              requestProfile: (req) =>
                Effect.succeed({
                  kind: "ok",
                  status: {
                    requestedProfile: req.profile,
                    effectiveProfile: "minimal",
                    modelFacingToolCount: 1,
                    toolNames: ["shell"],
                    toolSchemaBytes: 240,
                    verifiedMinimal: true,
                    verificationStatus: "verified-minimal",
                    provider: "hanzod",
                    sandboxMode: req.sandboxMode,
                    fallbackReason: null,
                  },
                }),
            },
          });

          const modelSelection: ModelSelection = {
            instanceId: ProviderInstanceId.make("hanzoGen"),
            model: "zen5",
          };
          const minimalPolicy = ProviderAdapter.ProviderAdapterV2RuntimePolicy.make({
            runtimeMode: "auto-accept-edits",
            interactionMode: "default",
            harnessProfile: "minimal",
            cwd: process.cwd(),
          });

          const session = yield* verifiedZapAdapter.openSession({
            threadId: ThreadId.make("thread:zap-ok"),
            providerSessionId: ProviderSessionId.make("session:zap-ok"),
            modelSelection,
            runtimePolicy: minimalPolicy,
          });
          assert.equal(openCalls, 1);
          assert.deepEqual(session.providerSession.harnessStatus, {
            requestedProfile: "minimal",
            effectiveProfile: "minimal",
            modelFacingToolCount: 1,
            toolNames: ["shell"],
            toolSchemaBytes: 240,
            verifiedMinimal: true,
            verificationStatus: "verified-minimal",
            provider: "hanzod",
            sandboxMode: "workspace-write",
            fallbackReason: null,
          });

          // When hanzod rejects minimal over ZAP, fail closed before spawning any process
          const rejectedZapAdapter = yield* makeCodexAdapterForTest({
            driver: HANZO_GEN_DRIVER_KIND,
            clientFactory: {
              open: () => {
                openCalls += 1;
                return Effect.succeed(makeStubCodexClient({}));
              },
            },
            hanzodHarnessZap: {
              requestProfile: () =>
                Effect.succeed({
                  kind: "unsupported",
                  detail: "hanzod minimal profile disabled by policy",
                }),
            },
          });
          const rejectedExit = yield* rejectedZapAdapter
            .openSession({
              threadId: ThreadId.make("thread:zap-rejected"),
              providerSessionId: ProviderSessionId.make("session:zap-rejected"),
              modelSelection,
              runtimePolicy: minimalPolicy,
            })
            .pipe(Effect.exit);
          assert.isTrue(Exit.isFailure(rejectedExit));
          assert.equal(openCalls, 1);
          const reason =
            rejectedExit._tag === "Failure" ? rejectedExit.cause.reasons[0] : undefined;
          const error = reason?._tag === "Fail" ? reason.error : undefined;
          assert.isTrue(ProviderAdapter.isProviderAdapterHarnessProfileUnsupportedError(error));
          assert.include(knownProviderFailureMessage(error) ?? "", "disabled by policy");
        }).pipe(Effect.provide(codexTestDeps)),
      ),
  );
});
