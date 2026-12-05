import { WS_METHODS, type EnvironmentId } from "@hanzo/dev-contracts";
import {
  createEnvironmentRpcCommand,
  createEnvironmentRpcQueryAtomFamily,
} from "@hanzo/dev-client-runtime/state/runtime";
import * as Effect from "effect/Effect";
import type { AtomRegistry } from "effect/reactivity";

import { connectionAtomRuntime } from "../connection/runtime";

export const freehandSuitesAtomFamily = createEnvironmentRpcQueryAtomFamily(connectionAtomRuntime, {
  label: "environment-data:freehand:suites",
  tag: WS_METHODS.harnessFreehandSuites,
  staleTimeMs: 60_000,
});

export const freehandCloudResultsAtomFamily = createEnvironmentRpcQueryAtomFamily(
  connectionAtomRuntime,
  {
    label: "environment-data:freehand:cloud-results",
    tag: WS_METHODS.harnessFreehandCloudResults,
    staleTimeMs: 10_000,
  },
);

export const runFreehandEvalCommand = createEnvironmentRpcCommand(connectionAtomRuntime, {
  label: "environment-data:freehand:run",
  tag: WS_METHODS.harnessFreehandRun,
  onSuccess: (
    { environmentId }: { readonly environmentId: EnvironmentId },
    registry: AtomRegistry.AtomRegistry,
  ) =>
    Effect.sync(() => {
      registry.refresh(
        freehandCloudResultsAtomFamily({
          environmentId,
          input: { limit: 50 },
        }),
      );
    }),
});
