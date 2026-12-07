import {
  FreehandCloudResultsReport,
  FreehandEvalError,
  FreehandEvalReceipt,
  FreehandSuitesResult,
  type FreehandCloudResultsInput,
  type FreehandEvalRunInput,
} from "@hanzo/dev-contracts";
import * as Config from "effect/Config";
import * as Duration from "effect/Duration";
import * as Effect from "effect/Effect";
import * as Option from "effect/Option";
import { ChildProcess, ChildProcessSpawner } from "effect/process";
import * as Schema from "effect/Schema";
import * as Stream from "effect/Stream";
import { resolveDefaultHanzoGenBinary } from "../provider/hanzoLocalIdentity.ts";

const DEFAULT_TIMEOUT_MS = 10 * 60 * 1000;

const decodeUnknownJson = Schema.decodeUnknownEffect(Schema.fromJsonString(Schema.Unknown));
const decodeSuitesResult = Schema.decodeUnknownEffect(FreehandSuitesResult);
const decodeReceipt = Schema.decodeUnknownEffect(FreehandEvalReceipt);
const decodeCloudReport = Schema.decodeUnknownEffect(FreehandCloudResultsReport);

const hanzoGenBinConfig = Config.option(Config.String("HANZO_GEN_BIN"));

const resolveGenExe = Effect.fn("FreehandEvalService.resolveGenExe")(function* () {
  const fromEnv = yield* hanzoGenBinConfig.pipe(Effect.orElseSucceed(Option.none));
  if (Option.isSome(fromEnv) && fromEnv.value.trim().length > 0) {
    return fromEnv.value.trim();
  }
  const resolved = yield* resolveDefaultHanzoGenBinary();
  return resolved ?? "gen";
});

const runGenJson = Effect.fn("FreehandEvalService.runGenJson")(function* (
  args: ReadonlyArray<string>,
  timeoutMs = DEFAULT_TIMEOUT_MS,
) {
  const bin = yield* resolveGenExe();
  const spawner = yield* ChildProcessSpawner.ChildProcessSpawner;

  const { stdout, stderr, exitCode } = yield* Effect.scoped(
    Effect.gen(function* () {
      const child = yield* spawner.spawn(
        ChildProcess.make(bin, args, {
          stdin: "ignore",
          stdout: "pipe",
          stderr: "pipe",
        }),
      );
      const [outText, errText, code] = yield* Effect.all(
        [
          child.stdout.pipe(Stream.decodeText(), Stream.mkString),
          child.stderr.pipe(Stream.decodeText(), Stream.mkString),
          child.exitCode,
        ],
        { concurrency: "unbounded" },
      );
      return { stdout: outText, stderr: errText, exitCode: code };
    }),
  ).pipe(
    Effect.timeout(Duration.millis(timeoutMs)),
    Effect.mapError(
      (err) =>
        new FreehandEvalError({
          message: `hanzo-gen failed (${bin} ${args.slice(0, 3).join(" ")}): ${String(err).slice(0, 600)}`,
        }),
    ),
  );

  if (exitCode !== 0) {
    const detail = (stderr.trim() || stdout.trim() || `exit code ${exitCode}`).slice(0, 600);
    return yield* new FreehandEvalError({
      message: `hanzo-gen failed (${bin} ${args.slice(0, 3).join(" ")}): ${detail}`,
    });
  }

  return yield* decodeUnknownJson(stdout).pipe(
    Effect.mapError(
      (err) =>
        new FreehandEvalError({
          message: `failed to decode hanzo-gen JSON output: ${String(err).slice(0, 600)}`,
        }),
    ),
  );
});

export const listFreehandSuites = Effect.fn("FreehandEvalService.listFreehandSuites")(function* () {
  const raw = yield* runGenJson(["harness", "freehand", "suites", "--json"], 30_000);
  const wrapped = Array.isArray(raw) ? { suites: raw } : raw;
  return yield* decodeSuitesResult(wrapped).pipe(
    Effect.mapError(
      (err) =>
        new FreehandEvalError({
          message: `invalid freehand suites payload: ${String(err)}`,
        }),
    ),
  );
});

export const runFreehandEval = Effect.fn("FreehandEvalService.runFreehandEval")(function* (
  input: FreehandEvalRunInput,
) {
  const args: string[] = ["harness", "freehand", "run", "--json", "--source", "desktop"];
  if (input.suite) {
    args.push("--suite", input.suite);
  }
  if (input.profile) {
    args.push("--profile", input.profile);
  }
  if (input.model && input.model.trim().length > 0) {
    args.push("--model", input.model.trim());
  }
  if (input.mock) {
    args.push("--mock");
  }
  if (input.share) {
    args.push("--share");
  }
  if (input.dataset) {
    args.push("--dataset", input.dataset);
  }
  if (input.maxSteps !== undefined) {
    args.push("--max-steps", String(input.maxSteps));
  }

  const raw = yield* runGenJson(args, DEFAULT_TIMEOUT_MS);
  return yield* decodeReceipt(raw).pipe(
    Effect.mapError(
      (err) =>
        new FreehandEvalError({
          message: `invalid freehand receipt payload: ${String(err)}`,
        }),
    ),
  );
});

export const listFreehandCloudResults = Effect.fn(
  "FreehandEvalService.listFreehandCloudResults",
)(function* (input: FreehandCloudResultsInput) {
  const args: string[] = ["harness", "freehand", "results", "--json"];
  if (input.dataset) {
    args.push("--dataset", input.dataset);
  }
  if (input.suite && input.suite.trim().length > 0) {
    args.push("--suite", input.suite.trim());
  }
  if (input.model && input.model.trim().length > 0) {
    args.push("--model", input.model.trim());
  }
  if (input.limit !== undefined) {
    args.push("--limit", String(input.limit));
  }
  const raw = yield* runGenJson(args, 45_000);
  return yield* decodeCloudReport(raw).pipe(
    Effect.mapError(
      (err) =>
        new FreehandEvalError({
          message: `invalid freehand cloud results payload: ${String(err)}`,
        }),
    ),
  );
});
