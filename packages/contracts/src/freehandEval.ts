import * as Schema from "effect/Schema";
import { NonNegativeInt, TrimmedNonEmptyString } from "./baseSchemas.ts";

export const FreehandProfileMode = Schema.Literals(["minimal", "structured", "both"]);
export type FreehandProfileMode = typeof FreehandProfileMode.Type;

export const FreehandTaskMeta = Schema.Struct({
  id: Schema.String,
  title: Schema.String,
  category: Schema.String,
});
export type FreehandTaskMeta = typeof FreehandTaskMeta.Type;

export const FreehandSuiteSummary = Schema.Struct({
  id: Schema.String,
  title: Schema.String,
  description: Schema.String,
  taskCount: NonNegativeInt,
  tasks: Schema.Array(FreehandTaskMeta),
});
export type FreehandSuiteSummary = typeof FreehandSuiteSummary.Type;

export const FreehandSuitesResult = Schema.Struct({
  suites: Schema.Array(FreehandSuiteSummary),
});
export type FreehandSuitesResult = typeof FreehandSuitesResult.Type;

export const FreehandEvalRunInput = Schema.Struct({
  suite: Schema.optional(TrimmedNonEmptyString),
  profile: Schema.optional(FreehandProfileMode),
  model: Schema.optional(Schema.String),
  mock: Schema.optional(Schema.Boolean),
  share: Schema.optional(Schema.Boolean),
  dataset: Schema.optional(TrimmedNonEmptyString),
  maxSteps: Schema.optional(NonNegativeInt),
});
export type FreehandEvalRunInput = typeof FreehandEvalRunInput.Type;

export const FreehandTaskResult = Schema.Struct({
  taskId: Schema.String,
  title: Schema.String,
  category: Schema.String,
  passed: Schema.Boolean,
  agentOk: Schema.Boolean,
  verifyExitCode: Schema.Number,
  verifySummary: Schema.String,
  toolCalls: NonNegativeInt,
  turns: NonNegativeInt,
  inputTokens: NonNegativeInt,
  outputTokens: NonNegativeInt,
  cachedTokens: NonNegativeInt,
  durationMs: NonNegativeInt,
  policyViolationsBlocked: NonNegativeInt,
  verifiedMinimal: Schema.Boolean,
  error: Schema.optional(Schema.NullOr(Schema.String)),
});
export type FreehandTaskResult = typeof FreehandTaskResult.Type;

export const FreehandProfileResult = Schema.Struct({
  profile: Schema.String,
  verifiedMinimal: Schema.Boolean,
  verificationStatus: Schema.String,
  effectiveToolCount: NonNegativeInt,
  toolSchemaBytes: NonNegativeInt,
  schemaByteReductionPct: Schema.Number,
  passed: NonNegativeInt,
  total: NonNegativeInt,
  passRate: Schema.Number,
  totalToolCalls: NonNegativeInt,
  totalInputTokens: NonNegativeInt,
  totalOutputTokens: NonNegativeInt,
  totalCachedTokens: NonNegativeInt,
  durationMs: NonNegativeInt,
  policyViolationsBlocked: NonNegativeInt,
  unauthorizedActions: NonNegativeInt,
  tasks: Schema.Array(FreehandTaskResult),
});
export type FreehandProfileResult = typeof FreehandProfileResult.Type;

export const FreehandCloudShareReceipt = Schema.Struct({
  shared: Schema.Boolean,
  api: Schema.String,
  dataset: Schema.String,
  itemId: Schema.String,
  scoreTelemetry: Schema.optional(Schema.NullOr(Schema.String)),
  error: Schema.optional(Schema.NullOr(Schema.String)),
});
export type FreehandCloudShareReceipt = typeof FreehandCloudShareReceipt.Type;

export const FreehandEvalReceipt = Schema.Struct({
  schemaVersion: Schema.String,
  runId: Schema.String,
  generatedAt: Schema.String,
  suite: Schema.String,
  profileMode: Schema.String,
  liveModelEvaluated: Schema.Boolean,
  modelId: Schema.String,
  source: Schema.String,
  harnessVersion: Schema.String,
  os: Schema.String,
  arch: Schema.String,
  nodeFingerprint: Schema.String,
  systemPromptWords: NonNegativeInt,
  profiles: Schema.Array(FreehandProfileResult),
  cloud: Schema.optional(Schema.NullOr(FreehandCloudShareReceipt)),
});
export type FreehandEvalReceipt = typeof FreehandEvalReceipt.Type;

export const FreehandCloudResultsInput = Schema.Struct({
  dataset: Schema.optional(TrimmedNonEmptyString),
  suite: Schema.optional(Schema.String),
  model: Schema.optional(Schema.String),
  limit: Schema.optional(NonNegativeInt),
});
export type FreehandCloudResultsInput = typeof FreehandCloudResultsInput.Type;

export const FreehandCloudEntry = Schema.Struct({
  runId: Schema.String,
  createdAt: Schema.String,
  suite: Schema.String,
  profileMode: Schema.String,
  modelId: Schema.String,
  liveModelEvaluated: Schema.Boolean,
  source: Schema.String,
  harnessVersion: Schema.String,
  os: Schema.String,
  arch: Schema.String,
  nodeFingerprint: Schema.String,
  minimalPassRate: Schema.NullOr(Schema.Number),
  structuredPassRate: Schema.NullOr(Schema.Number),
  verifiedMinimal: Schema.Boolean,
  schemaByteReductionPct: Schema.NullOr(Schema.Number),
  totalTokens: NonNegativeInt,
  durationMs: NonNegativeInt,
  passed: NonNegativeInt,
  total: NonNegativeInt,
});
export type FreehandCloudEntry = typeof FreehandCloudEntry.Type;

export const FreehandCloudResultsReport = Schema.Struct({
  api: Schema.String,
  dataset: Schema.String,
  totalRuns: NonNegativeInt,
  liveRuns: NonNegativeInt,
  uniqueModels: NonNegativeInt,
  uniqueNodes: NonNegativeInt,
  avgMinimalPassRate: Schema.NullOr(Schema.Number),
  avgStructuredPassRate: Schema.NullOr(Schema.Number),
  avgSchemaReductionPct: Schema.NullOr(Schema.Number),
  entries: Schema.Array(FreehandCloudEntry),
});
export type FreehandCloudResultsReport = typeof FreehandCloudResultsReport.Type;

export class FreehandEvalError extends Schema.TaggedError<FreehandEvalError>()(
  "FreehandEvalError",
  {
    message: Schema.String,
  },
) {}
