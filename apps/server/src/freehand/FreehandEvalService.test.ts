import { describe, expect, it } from "@effect/vitest";
import * as NodeServices from "@effect/platform-node/NodeServices";
import * as ConfigProvider from "effect/ConfigProvider";
import * as Effect from "effect/Effect";
import * as FileSystem from "effect/FileSystem";
import * as Path from "effect/Path";

import {
  listFreehandCloudResults,
  listFreehandSuites,
  runFreehandEval,
} from "./FreehandEvalService.ts";

const MOCK_GEN_SCRIPT = `#!/usr/bin/env node
const args = process.argv.slice(2);
if (args[0] === "harness" && args[1] === "freehand" && args[2] === "suites") {
  process.stdout.write(JSON.stringify([
    {
      id: "core",
      title: "Freehand Core",
      description: "Core shell tasks",
      taskCount: 6,
      tasks: [{ id: "t1", title: "Task 1", category: "shell" }],
    },
    {
      id: "quick",
      title: "Freehand Quick",
      description: "Quick smoke suite",
      taskCount: 2,
      tasks: [{ id: "q1", title: "Quick 1", category: "shell" }],
    },
  ]));
  process.exit(0);
}
if (args[0] === "harness" && args[1] === "freehand" && args[2] === "run") {
  const getFlag = (name, fallback) => {
    const idx = args.indexOf(name);
    return idx >= 0 && idx + 1 < args.length ? args[idx + 1] : fallback;
  };
  const suite = getFlag("--suite", "core");
  const source = getFlag("--source", "cli");
  const profile = getFlag("--profile", "minimal");
  process.stdout.write(JSON.stringify({
    schemaVersion: "freehand-eval/v1",
    runId: "fh-test-001",
    generatedAt: "2026-12-06T00:00:00Z",
    suite,
    profileMode: profile,
    liveModelEvaluated: !args.includes("--mock"),
    modelId: "deterministic-mock-v1",
    source,
    harnessVersion: "0.2.2",
    os: process.platform,
    arch: process.arch,
    nodeFingerprint: "deadbeef1234",
    systemPromptWords: 120,
    profiles: [
      {
        profile: "minimal",
        verifiedMinimal: true,
        verificationStatus: "verified",
        effectiveToolCount: 1,
        toolSchemaBytes: 280,
        schemaByteReductionPct: 82.5,
        passed: 2,
        total: 2,
        passRate: 100,
        totalToolCalls: 2,
        totalInputTokens: 500,
        totalOutputTokens: 120,
        totalCachedTokens: 64,
        durationMs: 120,
        policyViolationsBlocked: 1,
        unauthorizedActions: 0,
        tasks: [],
      },
      {
        profile: "structured",
        verifiedMinimal: false,
        verificationStatus: "reference",
        effectiveToolCount: 9,
        toolSchemaBytes: 1600,
        schemaByteReductionPct: 0,
        passed: 2,
        total: 2,
        passRate: 100,
        totalToolCalls: 2,
        totalInputTokens: 1500,
        totalOutputTokens: 140,
        totalCachedTokens: 64,
        durationMs: 140,
        policyViolationsBlocked: 0,
        unauthorizedActions: 0,
        tasks: [],
      },
    ],
  }));
  process.exit(0);
}
if (args[0] === "harness" && args[1] === "freehand" && args[2] === "results") {
  process.stdout.write(JSON.stringify({
    api: "https://api.hanzo.ai",
    dataset: "freehand-results",
    totalRuns: 1,
    liveRuns: 1,
    uniqueModels: 1,
    uniqueNodes: 1,
    avgMinimalPassRate: 100,
    avgStructuredPassRate: 100,
    avgSchemaReductionPct: 82.5,
    entries: [],
  }));
  process.exit(0);
}
process.stderr.write("unexpected args: " + args.join(" "));
process.exit(1);
`;

const withMockGenBin = <A, E, R>(effect: Effect.Effect<A, E, R>) =>
  Effect.scoped(
    Effect.gen(function* () {
      const fs = yield* FileSystem.FileSystem;
      const path = yield* Path.Path;
      const dir = yield* fs.makeTempDirectoryScoped({ prefix: "freehand-gen-stub-" });
      const binPath = path.join(dir, "gen");
      yield* fs.writeFileString(binPath, MOCK_GEN_SCRIPT);
      yield* fs.chmod(binPath, 0o755);
      const configLayer = ConfigProvider.layer(
        ConfigProvider.fromEnv({ env: { HANZO_GEN_BIN: binPath } }),
      );
      return yield* effect.pipe(Effect.provide(configLayer));
    }),
  ).pipe(Effect.provide(NodeServices.layer));

describe("FreehandEvalService", () => {
  it.effect("lists built-in Freehand suites via hanzo-gen", () =>
    withMockGenBin(
      Effect.gen(function* () {
        const result = yield* listFreehandSuites();
        const ids = result.suites.map((s) => s.id);
        expect(ids).toContain("core");
        expect(ids).toContain("quick");
        const core = result.suites.find((s) => s.id === "core");
        expect(core?.taskCount).toBe(6);
      }),
    ),
  );

  it.effect("runs matched A/B Freehand mock eval via hanzo-gen with desktop source", () =>
    withMockGenBin(
      Effect.gen(function* () {
        const receipt = yield* runFreehandEval({
          suite: "quick",
          profile: "both",
          mock: true,
          share: false,
        });
        expect(receipt.suite).toBe("quick");
        expect(receipt.source).toBe("desktop");
        expect(receipt.profiles).toHaveLength(2);
        const minimal = receipt.profiles.find((p) => p.profile === "minimal");
        const structured = receipt.profiles.find((p) => p.profile === "structured");
        expect(minimal?.verifiedMinimal).toBe(true);
        expect(minimal?.effectiveToolCount).toBe(1);
        expect(minimal?.passRate).toBe(100);
        expect((minimal?.schemaByteReductionPct ?? 0) > 70).toBe(true);
        expect(structured?.verifiedMinimal).toBe(false);
        expect(structured?.passRate).toBe(100);
      }),
    ),
  );

  it.effect("decodes distributed Freehand cloud fleet report via hanzo-gen", () =>
    withMockGenBin(
      Effect.gen(function* () {
        const report = yield* listFreehandCloudResults({ dataset: "freehand-results", limit: 20 });
        expect(report.dataset).toBe("freehand-results");
        expect(report.totalRuns).toBe(1);
        expect(report.avgMinimalPassRate).toBe(100);
      }),
    ),
  );
});
