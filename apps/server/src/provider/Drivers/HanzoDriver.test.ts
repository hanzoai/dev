import * as CodexInstallation from "../CodexInstallation.ts";
import * as CodexManagedTokenBroker from "../CodexManagedTokenBroker.ts";
import * as ServerSecretStore from "../../auth/ServerSecretStore.ts";
import * as ServerEnvironment from "../../environment/ServerEnvironment.ts";
// @effect-diagnostics nodeBuiltinImport:off
import * as NodeCrypto from "@effect/platform-node/NodeCrypto";
import * as NodeServices from "@effect/platform-node/NodeServices";
import * as NodePath from "node:path";
import { expect, it } from "@effect/vitest";
import {
  EnvironmentId,
  ProviderInstanceId,
  ProviderSessionId,
  ThreadId,
} from "@hanzo/dev-contracts";
import * as HostProcess from "@hanzo/dev-shared/HostProcess";
import * as Effect from "effect/Effect";
import * as FileSystem from "effect/FileSystem";
import * as Layer from "effect/Layer";
import { HttpClient } from "effect/http";
import * as ChildProcessSpawner from "effect/process/ChildProcessSpawner";

import * as BackgroundPolicy from "../../background/BackgroundPolicy.ts";
import * as ServerConfig from "../../config.ts";
import * as ServerSettings from "../../serverSettings.ts";
import * as ResetCreditCoordinator from "../resetCreditCoordinator.ts";
import * as ProviderLatestVersions from "@hanzo/dev-provider-core/server/ProviderLatestVersions";
import * as McpProviderSessions from "@hanzo/dev-provider-core/server/McpProviderSessions";
import * as ProviderEventLoggers from "@hanzo/dev-provider-core/server/ProviderEventLoggers";
import * as ModelManifest from "../ModelManifest.ts";
import { codexAppServerArgs } from "../codexLaunchArgs.ts";
import * as CodexAdapterV2 from "../../orchestration-v2/Adapters/CodexAdapterV2.ts";
import * as IdAllocator from "@hanzo/dev-provider-core/server/IdAllocator";
import * as ProviderAdapter from "@hanzo/dev-provider-core/server/ProviderAdapter";
import * as PortScanner from "../../preview/PortScanner.ts";
import * as ProviderHostLive from "../ProviderHostLive.ts";
import { HanzoDriver } from "./HanzoDriver.ts";
import { HanzoGenDriver } from "./HanzoGenDriver.ts";

const layerDeps = ServerConfig.layerTest(process.cwd(), {
  prefix: "hanzo-native-gen-driver-",
}).pipe(
  Layer.provideMerge(Layer.mergeAll(NodeServices.layer, NodeCrypto.layer)),
  Layer.provideMerge(IdAllocator.layer),
  Layer.provideMerge(McpProviderSessions.layer),
  Layer.provideMerge(PortScanner.layerTest),
  Layer.provideMerge(
    Layer.mock(CodexAdapterV2.CodexAppServerClientFactory)({
      open: () => Effect.die("Unexpected Codex session open"),
    }),
  ),
  Layer.provideMerge(
    Layer.mock(CodexInstallation.CodexInstallation)({
      managedDirectory: "unused-managed-installation",
    }),
  ),
  Layer.provideMerge(Layer.mock(ServerSecretStore.ServerSecretStore)({})),
  Layer.provideMerge(
    Layer.mock(CodexManagedTokenBroker.CodexManagedTokenBroker)({
      endpoint: Effect.succeed("unused-private-pipe"),
      awaitIdle: Effect.void,
    }),
  ),
  Layer.provideMerge(
    Layer.succeed(ServerEnvironment.ServerEnvironmentIdentity, {
      getEnvironmentId: Effect.succeed(EnvironmentId.make("00000000-0000-4000-8000-000000000002")),
    }),
  ),
  Layer.provideMerge(ServerSettings.layerTest()),
  Layer.provideMerge(ModelManifest.layerTest),
  Layer.provideMerge(ResetCreditCoordinator.layerTest),
  Layer.provideMerge(
    Layer.mock(BackgroundPolicy.BackgroundPolicy)({
      shouldRunScopeWork: () => Effect.succeed(false),
    }),
  ),
  Layer.provideMerge(
    Layer.succeed(
      ProviderEventLoggers.ProviderEventLoggers,
      ProviderEventLoggers.NoOpProviderEventLoggers,
    ),
  ),
  Layer.provideMerge(ProviderLatestVersions.layer),
  Layer.provideMerge(
    Layer.succeed(
      HttpClient.HttpClient,
      HttpClient.make(() => Effect.die("Disabled Hanzo driver must not make an HTTP request")),
    ),
  ),
);
const layerTest = ProviderHostLive.layer.pipe(Layer.provideMerge(layerDeps));

const noSpawn = ChildProcessSpawner.make(() =>
  Effect.die("Disabled Hanzo driver must not spawn a process"),
);

it.layer(layerTest)("HanzoDriver and HanzoGenDriver native gen cutover", (it) => {
  it.effect(
    "launches standalone gen with app-server argv for both HanzoDriver and HanzoGenDriver",
    () =>
      Effect.gen(function* () {
        const fs = yield* FileSystem.FileSystem;
        const tmpHome = yield* fs.makeTempDirectoryScoped({ prefix: "hanzo-driver-gen-" });
        const binDir = NodePath.join(tmpHome, ".local", "bin");
        yield* fs.makeDirectory(binDir, { recursive: true });
        const genPath = NodePath.join(binDir, "gen");
        const hanzoPath = NodePath.join(binDir, "hanzo");
        const legacyDevPath = NodePath.join(binDir, "dev");
        yield* fs.writeFileString(genPath, "#!/bin/sh\n");
        yield* fs.writeFileString(hanzoPath, "#!/bin/sh\n");
        yield* fs.writeFileString(legacyDevPath, "#!/bin/sh\n");

        const isolatedFs = {
          ...fs,
          exists: (target: string) =>
            target.startsWith(tmpHome) ? fs.exists(target) : Effect.succeed(false),
        };
        const launches: Array<
          Parameters<CodexAdapterV2.CodexAppServerClientFactoryShape["open"]>[0]
        > = [];
        const clientFactory = CodexAdapterV2.CodexAppServerClientFactory.of({
          open: (launch) =>
            Effect.sync(() => launches.push(launch)).pipe(
              Effect.andThen(Effect.die("Stop after recording launch")),
            ),
        });

        const hanzoInstance = yield* HanzoDriver.create({
          instanceId: ProviderInstanceId.make("hanzo"),
          displayName: "Hanzo",
          enabled: false,
          environment: [],
          config: HanzoDriver.defaultConfig(),
        }).pipe(
          Effect.provideService(HostProcess.HomeDirectory, tmpHome),
          Effect.provideService(HostProcess.Platform, "linux"),
          Effect.provideService(HostProcess.Environment, { PATH: binDir }),
          Effect.provideService(FileSystem.FileSystem, isolatedFs),
          Effect.provideService(CodexAdapterV2.CodexAppServerClientFactory, clientFactory),
        );

        const genInstance = yield* HanzoGenDriver.create({
          instanceId: ProviderInstanceId.make("hanzoGen"),
          displayName: "Hanzo Gen",
          enabled: false,
          environment: [],
          config: HanzoGenDriver.defaultConfig(),
        }).pipe(
          Effect.provideService(HostProcess.HomeDirectory, tmpHome),
          Effect.provideService(HostProcess.Platform, "linux"),
          Effect.provideService(HostProcess.Environment, { PATH: binDir }),
          Effect.provideService(FileSystem.FileSystem, isolatedFs),
          Effect.provideService(CodexAdapterV2.CodexAppServerClientFactory, clientFactory),
        );

        for (const instance of [hanzoInstance, genInstance]) {
          yield* instance.orchestrationAdapter
            .openSession({
              threadId: ThreadId.make(`thread-${instance.instanceId}`),
              providerSessionId: ProviderSessionId.make(`session-${instance.instanceId}`),
              modelSelection: { instanceId: instance.instanceId, model: "enso-auto" },
              runtimePolicy: ProviderAdapter.ProviderAdapterV2RuntimePolicy.make({
                runtimeMode: "full-access",
                interactionMode: "default",
                cwd: tmpHome,
              }),
            })
            .pipe(Effect.scoped, Effect.exit);
        }

        expect(launches).toHaveLength(2);
        for (const launch of launches) {
          expect(launch.settings.binaryPath).toBe(genPath);
          expect(launch.environment.HANZO_GEN_BINARY).toBe(genPath);
          expect(
            codexAppServerArgs(launch.settings.launchArgs, launch.settings.binaryPath),
          ).toEqual(["app-server", "-c", "thread_unload_delay_secs=0"]);
        }
      }).pipe(
        Effect.provideService(ChildProcessSpawner.ChildProcessSpawner, noSpawn),
        Effect.scoped,
      ),
  );

  it.effect(
    "falls back to hanzo CLI (`hanzo gen app-server`) when standalone gen is absent, ignoring legacy dev",
    () =>
      Effect.gen(function* () {
        const fs = yield* FileSystem.FileSystem;
        const tmpHome = yield* fs.makeTempDirectoryScoped({ prefix: "hanzo-driver-fallback-" });
        const binDir = NodePath.join(tmpHome, ".local", "bin");
        yield* fs.makeDirectory(binDir, { recursive: true });
        const hanzoPath = NodePath.join(binDir, "hanzo");
        const legacyDevPath = NodePath.join(binDir, "dev");
        yield* fs.writeFileString(hanzoPath, "#!/bin/sh\n");
        yield* fs.writeFileString(legacyDevPath, "#!/bin/sh\n");

        const isolatedFs = {
          ...fs,
          exists: (target: string) =>
            target.startsWith(tmpHome) ? fs.exists(target) : Effect.succeed(false),
        };
        const launches: Array<
          Parameters<CodexAdapterV2.CodexAppServerClientFactoryShape["open"]>[0]
        > = [];
        const clientFactory = CodexAdapterV2.CodexAppServerClientFactory.of({
          open: (launch) =>
            Effect.sync(() => launches.push(launch)).pipe(
              Effect.andThen(Effect.die("Stop after recording launch")),
            ),
        });

        const hanzoInstance = yield* HanzoDriver.create({
          instanceId: ProviderInstanceId.make("hanzo"),
          displayName: "Hanzo",
          enabled: false,
          environment: [],
          config: HanzoDriver.defaultConfig(),
        }).pipe(
          Effect.provideService(HostProcess.HomeDirectory, tmpHome),
          Effect.provideService(HostProcess.Platform, "linux"),
          Effect.provideService(HostProcess.Environment, { PATH: binDir }),
          Effect.provideService(FileSystem.FileSystem, isolatedFs),
          Effect.provideService(CodexAdapterV2.CodexAppServerClientFactory, clientFactory),
        );

        const genInstance = yield* HanzoGenDriver.create({
          instanceId: ProviderInstanceId.make("hanzoGen"),
          displayName: "Hanzo Gen",
          enabled: false,
          environment: [],
          config: HanzoGenDriver.defaultConfig(),
        }).pipe(
          Effect.provideService(HostProcess.HomeDirectory, tmpHome),
          Effect.provideService(HostProcess.Platform, "linux"),
          Effect.provideService(HostProcess.Environment, { PATH: binDir }),
          Effect.provideService(FileSystem.FileSystem, isolatedFs),
          Effect.provideService(CodexAdapterV2.CodexAppServerClientFactory, clientFactory),
        );

        for (const instance of [hanzoInstance, genInstance]) {
          yield* instance.orchestrationAdapter
            .openSession({
              threadId: ThreadId.make(`fallback-${instance.instanceId}`),
              providerSessionId: ProviderSessionId.make(`fallback-session-${instance.instanceId}`),
              modelSelection: { instanceId: instance.instanceId, model: "enso-auto" },
              runtimePolicy: ProviderAdapter.ProviderAdapterV2RuntimePolicy.make({
                runtimeMode: "full-access",
                interactionMode: "default",
                cwd: tmpHome,
              }),
            })
            .pipe(Effect.scoped, Effect.exit);
        }

        expect(launches).toHaveLength(2);
        for (const launch of launches) {
          expect(launch.settings.binaryPath).toBe(hanzoPath);
          expect(launch.environment.HANZO_BINARY).toBe(hanzoPath);
          expect(
            codexAppServerArgs(launch.settings.launchArgs, launch.settings.binaryPath),
          ).toEqual(["gen", "app-server", "-c", "thread_unload_delay_secs=0"]);
        }
      }).pipe(
        Effect.provideService(ChildProcessSpawner.ChildProcessSpawner, noSpawn),
        Effect.scoped,
      ),
  );
});
