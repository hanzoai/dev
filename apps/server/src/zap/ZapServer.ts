import * as NodeNet from "node:net";
import {
  authScopeResponse,
  DEFAULT_HARNESS_PROFILE,
  makeExternalHarnessProfileStatus,
  makeNativeHarnessProfileStatus,
  ThreadId,
  type AuthSessionState,
  type HarnessProfileStatus,
} from "@hanzo/dev-contracts";
import * as Config from "effect/Config";
import * as DateTime from "effect/DateTime";
import * as NetAddress from "effect/net/NetAddress";
import * as Deferred from "effect/Deferred";
import * as Effect from "effect/Effect";
import * as Layer from "effect/Layer";
import * as FetchHttpClient from "effect/http/FetchHttpClient";
import * as Option from "effect/Option";
import * as RpcServer from "effect/rpc/RpcServer";
import * as SocketServer from "effect/socket/SocketServer";
import type * as Socket from "effect/socket/Socket";

import * as AnalyticsService from "../telemetry/AnalyticsService.ts";
import { makeHanzoIamConfig } from "../cloud/publicConfig.ts";
import { RpcSessions } from "../ws.ts";
import { layerIam, ZapAuth } from "./ZapAuth.ts";
import * as EnvironmentAuth from "../auth/EnvironmentAuth.ts";
import * as ServerEnvironment from "../environment/ServerEnvironment.ts";
import { makeShellSnapshotAnswer } from "../orchestration-v2/http.ts";
import * as ThreadManagementService from "../orchestration-v2/ThreadManagementService.ts";
import { isNativeHanzoRuntimeDriver } from "../provider/codexLaunchArgs.ts";
import { serveZapStream, ZapShellError, type ZapCalls, type ZapStream } from "./ZapSession.ts";
import { serveMux } from "./ZapMux.ts";

// A connection of the local ZAP stream (a unix socket, or loopback TCP) read as a byte stream.
const streamOf = (socket: NodeNet.Socket): ZapStream => {
  const chunks = socket[Symbol.asyncIterator]();
  socket.on("error", () => socket.destroy());
  return {
    read: async () => {
      const next = await chunks.next();
      return next.done ? null : new Uint8Array(next.value as Uint8Array);
    },
    write: (bytes) =>
      new Promise<void>((resolve, reject) =>
        socket.write(bytes, (error) => (error ? reject(error) : resolve())),
      ),
    close: () => void socket.end(),
  };
};

/** Mounts one socket as the only connection of a socket-server protocol, for one session. */
const mountSocket = Effect.fn("ZapServer.mountSocket")(function* (socket: Socket.Socket) {
  const ended = yield* Deferred.make<void>();
  const server = SocketServer.SocketServer.of({
    address: NetAddress.unixPathAddress("zap"),
    run: Effect.fn("ZapServer.run")((handler) =>
      handler(socket).pipe(
        Effect.ensuring(Deferred.succeed(ended, undefined)),
        Effect.andThen(Effect.never),
        Effect.orDie,
      ),
    ),
  });
  const protocol = yield* RpcServer.makeProtocolSocketServer.pipe(
    Effect.provideService(SocketServer.SocketServer, server),
  );
  return { protocol, attach: Deferred.await(ended) };
});

/** Where the local ZAP stream listens: a unix socket path, or a loopback TCP port. */
export type ZapListen =
  | { readonly socket: string; readonly port?: never; readonly fd?: never }
  | { readonly port: number; readonly socket?: never; readonly fd?: never }
  /** A descriptor hanzod passed: one stream carrying every session (see ZapMux). */
  | { readonly fd: number; readonly socket?: never; readonly port?: never };

/**
 * Serves the environment protocol over ZAP on a local stream: zip's WebTransport edge carries
 * each session's frames here unchanged. The first envelope's cap is checked here as an IAM bearer.
 */
export const layer = (listen: ZapListen) =>
  Layer.effectDiscard(
    Effect.gen(function* () {
      const sessions = yield* RpcSessions;
      const auth = yield* ZapAuth;
      const context = yield* Effect.context<AnalyticsService.AnalyticsService>();
      const serverEnvironment = yield* ServerEnvironment.ServerEnvironment;
      const serverAuth = yield* EnvironmentAuth.EnvironmentAuth;
      const threadManagement = yield* ThreadManagementService.ThreadManagementService;
      const answerShellSnapshot = yield* makeShellSnapshotAnswer;
      // The environment's HTTP answers, as native calls on the ZAP session: the same code.
      const calls: ZapCalls = {
        descriptor: serverEnvironment.getDescriptor,
        // What `/v1/auth/session` answers for a caller the stream has already authenticated.
        session: (session) =>
          serverAuth.getDescriptor().pipe(
            Effect.map(
              (auth) =>
                ({
                  authenticated: true,
                  auth,
                  ...authScopeResponse(session.scopes),
                  sessionMethod: session.method,
                  ...(session.expiresAt ? { expiresAt: DateTime.toUtc(session.expiresAt) } : {}),
                }) satisfies AuthSessionState,
            ),
          ),
        shell: (_session, query) =>
          answerShellSnapshot({
            ...(query.omitIdleSubagents === true || query.omitIdleSubagents === "1"
              ? { omitIdleSubagents: "1" }
              : {}),
            ...(query.omitOlderSettled === true || query.omitOlderSettled === "1"
              ? { omitOlderSettled: "1" }
              : {}),
            ...(query.resumeFrom === undefined ? {} : { resumeFrom: String(query.resumeFrom) }),
          }).pipe(Effect.mapError((cause) => new ZapShellError({ cause }))),
        harnessStatus: (_session, query) => {
          const rawThreadId = typeof query.threadId === "string" ? query.threadId.trim() : "";
          if (!rawThreadId) return Effect.succeed<HarnessProfileStatus | null>(null);
          return threadManagement.getThreadProjection(ThreadId.make(rawThreadId)).pipe(
            Effect.map((projection): HarnessProfileStatus | null => {
              const instanceId = projection.thread.modelSelection.instanceId;
              const activeProviderThread = projection.providerThreads.find(
                (candidate) => candidate.id === projection.thread.activeProviderThreadId,
              );
              const matchedSession =
                (activeProviderThread !== undefined &&
                activeProviderThread.providerInstanceId === instanceId
                  ? projection.providerSessions.findLast(
                      (candidate) =>
                        candidate.providerInstanceId === instanceId &&
                        candidate.id === activeProviderThread.providerSessionId,
                    )
                  : undefined) ??
                projection.providerSessions.findLast(
                  (candidate) => candidate.providerInstanceId === instanceId,
                );
              if (matchedSession?.harnessStatus != null) return matchedSession.harnessStatus;
              if (projection.thread.harnessStatus != null) return projection.thread.harnessStatus;
              if (matchedSession === undefined) return null;
              const requestedProfile = projection.thread.harnessProfile ?? DEFAULT_HARNESS_PROFILE;
              return isNativeHanzoRuntimeDriver(matchedSession.driver)
                ? makeNativeHarnessProfileStatus({
                    requestedProfile,
                    effectiveProfile: DEFAULT_HARNESS_PROFILE,
                    modelFacingToolCount: null,
                    toolNames: [],
                    toolSchemaBytes: null,
                    verifiedMinimal: false,
                    verificationStatus:
                      requestedProfile === "structured" ? "structured" : "external-unverified",
                    provider: matchedSession.driver,
                  })
                : makeExternalHarnessProfileStatus({
                    requestedProfile,
                    provider: matchedSession.driver,
                  });
            }),
            Effect.mapError((cause) => new ZapShellError({ cause })),
          );
        },
      };
      const runSession = (stream: ZapStream) =>
        serveZapStream(stream, calls, (session, socket) =>
          Effect.scoped(
            Effect.gen(function* () {
              const attach = yield* sessions.serve({
                session,
                clientAnalyticsProps: {},
                settingsClient: { secretReferences: false },
                mount: mountSocket(socket),
              });
              yield* attach;
            }),
          ),
        ).pipe(Effect.scoped, Effect.provideService(ZapAuth, auth), Effect.ignoreCause);
      const run = Effect.runForkWith(context);
      if (listen.fd !== undefined) {
        const fd = listen.fd;
        yield* Effect.acquireRelease(
          Effect.sync(() => serveMux(fd, (stream) => void run(runSession(stream)))),
          (close) => Effect.sync(close),
        );
        return;
      }
      yield* Effect.acquireRelease(
        Effect.callback<NodeNet.Server>((resume) => {
          const server = NodeNet.createServer((connection) =>
            run(runSession(streamOf(connection))),
          );
          server.once("listening", () => resume(Effect.succeed(server)));
          if (listen.socket !== undefined) {
            server.listen({ path: listen.socket, readableAll: false, writableAll: false });
          } else {
            server.listen({ host: "127.0.0.1", port: listen.port });
          }
        }),
        (server) => Effect.callback<void>((resume) => void server.close(() => resume(Effect.void))),
      );
    }),
  );

/** ZAP listens only where the environment names a socket or port; the person it serves is named there too. */
const ZapListenConfig = Config.all({
  socket: Config.String("HANZO_DEV_ZAP_SOCKET").pipe(Config.option),
  port: Config.Int("HANZO_DEV_ZAP_PORT").pipe(Config.option),
  fd: Config.Int("HANZO_DEV_ZAP_FD").pipe(Config.option),
  principal: Config.String("HANZO_DEV_ZAP_PRINCIPAL"),
}).pipe(Config.option);

/** ZAP when the environment names a stream; nothing otherwise. Tokens are checked against hanzo.id's JWKS. */
export const layerFromEnvironment = Layer.unwrap(
  Effect.gen(function* () {
    const config = yield* ZapListenConfig;
    if (Option.isNone(config)) return Layer.empty;
    const { socket, port, fd, principal } = config.value;
    const listen: ZapListen | undefined = Option.isSome(fd)
      ? { fd: fd.value }
      : Option.isSome(socket)
        ? { socket: socket.value }
        : Option.isSome(port)
          ? { port: port.value }
          : undefined;
    if (listen === undefined) return Layer.empty;
    const { iamIssuer, iamClientId } = yield* makeHanzoIamConfig();
    const auth = layerIam({ origin: iamIssuer, audience: iamClientId, principal }).pipe(
      Layer.provide(FetchHttpClient.layer),
    );
    return layer(listen).pipe(Layer.provide(auth));
  }),
);
