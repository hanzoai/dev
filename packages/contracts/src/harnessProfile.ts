import * as Schema from "effect/Schema";
import { NonNegativeInt, TrimmedNonEmptyString } from "./baseSchemas.ts";

export const HarnessProfile = Schema.Literals(["minimal", "adaptive", "structured"]);
export type HarnessProfile = typeof HarnessProfile.Type;
export const DEFAULT_HARNESS_PROFILE: HarnessProfile = "structured";

export const HARNESS_PROFILE_OPTIONS = [
  { value: "structured", label: "Structured" },
  { value: "adaptive", label: "Adaptive" },
  { value: "minimal", label: "Minimal (1 shell tool)" },
] as const;

export const isHarnessProfile = Schema.is(HarnessProfile);

export const HarnessVerificationStatus = Schema.Literals([
  "verified-minimal",
  "structured",
  "external-unverified",
]);
export type HarnessVerificationStatus = typeof HarnessVerificationStatus.Type;

export const HarnessProfileStatus = Schema.Struct({
  requestedProfile: HarnessProfile,
  effectiveProfile: HarnessProfile,
  modelFacingToolCount: Schema.NullOr(NonNegativeInt),
  toolNames: Schema.Array(Schema.String),
  toolSchemaBytes: Schema.NullOr(NonNegativeInt),
  verifiedMinimal: Schema.Boolean,
  verificationStatus: HarnessVerificationStatus,
  provider: TrimmedNonEmptyString,
  sandboxMode: Schema.optional(Schema.String),
  fallbackReason: Schema.optional(Schema.NullOr(Schema.String)),
});
export type HarnessProfileStatus = typeof HarnessProfileStatus.Type;

const PLATFORM_SHELL_TOOLS: ReadonlySet<string> = new Set([
  "shell",
  "exec",
  "local_shell",
  "shell_command",
  "bash",
  "zsh",
  "sh",
  "powershell",
  "pwsh",
  "cmd",
]);

function isPlatformShellToolName(toolName: string): boolean {
  return PLATFORM_SHELL_TOOLS.has(toolName.trim().toLowerCase());
}

export function isVerifiedMinimalHarnessStatus(
  status: Pick<
    HarnessProfileStatus,
    | "effectiveProfile"
    | "modelFacingToolCount"
    | "toolNames"
    | "verifiedMinimal"
    | "verificationStatus"
  >,
): boolean {
  return (
    status.effectiveProfile === "minimal" &&
    status.modelFacingToolCount === 1 &&
    status.toolNames.length === 1 &&
    isPlatformShellToolName(status.toolNames[0]!) &&
    status.verifiedMinimal === true &&
    status.verificationStatus === "verified-minimal"
  );
}

/**
 * External/ACP providers cannot prove their effective model-facing tool manifest from
 * control-plane or MCP config alone. Always report `external-unverified` and `verifiedMinimal: false`.
 */
export function makeExternalHarnessProfileStatus(input: {
  readonly requestedProfile?: HarnessProfile;
  readonly provider: string;
  readonly sandboxMode?: string;
  readonly fallbackReason?: string | null;
}): HarnessProfileStatus {
  const provider = input.provider.trim() || "external";
  return {
    requestedProfile: input.requestedProfile ?? DEFAULT_HARNESS_PROFILE,
    effectiveProfile: DEFAULT_HARNESS_PROFILE,
    modelFacingToolCount: null,
    toolNames: [],
    toolSchemaBytes: null,
    verifiedMinimal: false,
    verificationStatus: "external-unverified",
    provider,
    ...(input.sandboxMode === undefined ? {} : { sandboxMode: input.sandboxMode }),
    ...(input.fallbackReason === undefined ? {} : { fallbackReason: input.fallbackReason }),
  };
}

export function makeNativeHarnessProfileStatus(input: {
  readonly requestedProfile?: HarnessProfile;
  readonly effectiveProfile?: HarnessProfile;
  readonly modelFacingToolCount?: number | null;
  readonly toolNames?: ReadonlyArray<string>;
  readonly toolSchemaBytes?: number | null;
  readonly verifiedMinimal?: boolean;
  readonly verificationStatus?: HarnessVerificationStatus;
  readonly provider: string;
  readonly sandboxMode?: string;
  readonly fallbackReason?: string | null;
}): HarnessProfileStatus {
  const requestedProfile = input.requestedProfile ?? DEFAULT_HARNESS_PROFILE;
  const effectiveProfile = input.effectiveProfile ?? requestedProfile;
  const toolNames = input.toolNames ? [...input.toolNames] : [];
  const modelFacingToolCount =
    input.modelFacingToolCount !== undefined
      ? input.modelFacingToolCount
      : toolNames.length > 0
        ? toolNames.length
        : null;
  const toolSchemaBytes = input.toolSchemaBytes ?? null;
  const hasSingleProvenTool =
    modelFacingToolCount === 1 && toolNames.length === 1 && isPlatformShellToolName(toolNames[0]!);
  const verifiedMinimal =
    effectiveProfile === "minimal" &&
    hasSingleProvenTool &&
    input.verifiedMinimal !== false &&
    input.verificationStatus !== "external-unverified" &&
    input.verificationStatus !== "structured";
  const verificationStatus: HarnessVerificationStatus = verifiedMinimal
    ? "verified-minimal"
    : input.verificationStatus === "external-unverified"
      ? "external-unverified"
      : effectiveProfile === "structured"
        ? "structured"
        : "external-unverified";
  const provider = input.provider.trim() || "hanzo";
  return {
    requestedProfile,
    effectiveProfile,
    modelFacingToolCount,
    toolNames,
    toolSchemaBytes,
    verifiedMinimal,
    verificationStatus,
    provider,
    ...(input.sandboxMode === undefined ? {} : { sandboxMode: input.sandboxMode }),
    ...(input.fallbackReason === undefined ? {} : { fallbackReason: input.fallbackReason }),
  };
}

function asRecord(value: unknown): Record<string, unknown> | null {
  return typeof value === "object" && value !== null && !Array.isArray(value)
    ? (value as Record<string, unknown>)
    : null;
}

function readOptionalNonNegativeInt(value: unknown): number | null | undefined {
  if (value === null) return null;
  if (typeof value === "number" && Number.isInteger(value) && value >= 0) {
    return value;
  }
  return undefined;
}

function readStringArray(value: unknown): ReadonlyArray<string> | undefined {
  if (!Array.isArray(value)) return undefined;
  const result: Array<string> = [];
  for (const item of value) {
    if (typeof item === "string" && item.trim().length > 0) {
      result.push(item.trim());
    }
  }
  return result;
}

function readVerificationStatus(value: unknown): HarnessVerificationStatus | undefined {
  return value === "verified-minimal" || value === "structured" || value === "external-unverified"
    ? value
    : undefined;
}

/**
 * Parses a runtime-reported harness status/manifest payload (supporting both camelCase and
 * Rust serde snake_case keys) while enforcing fail-closed verification invariants.
 */
export function parseHarnessProfileStatusFromRuntime(
  raw: unknown,
  defaults: {
    readonly requestedProfile: HarnessProfile;
    readonly provider: string;
    readonly sandboxMode?: string;
    readonly allowVerifiedMinimal: boolean;
  },
): HarnessProfileStatus | null {
  const root = asRecord(raw);
  if (root === null) return null;
  const candidate =
    asRecord(root.harnessStatus) ??
    asRecord(root.harness_status) ??
    asRecord(root.harnessProfileStatus) ??
    asRecord(root.harness_profile_status) ??
    asRecord(root.harnessManifest) ??
    asRecord(root.harness_manifest) ??
    asRecord(root.effectiveManifest) ??
    asRecord(root.effective_manifest) ??
    root;

  const hasHarnessField =
    "effectiveProfile" in candidate ||
    "effective_profile" in candidate ||
    "requestedProfile" in candidate ||
    "requested_profile" in candidate ||
    "modelFacingToolCount" in candidate ||
    "model_facing_tool_count" in candidate ||
    "toolNames" in candidate ||
    "tool_names" in candidate ||
    "verificationStatus" in candidate ||
    "verification_status" in candidate ||
    "verifiedMinimal" in candidate ||
    "verified_minimal" in candidate;
  if (!hasHarnessField) return null;

  const rawRequested = candidate.requestedProfile ?? candidate.requested_profile;
  const rawEffective = candidate.effectiveProfile ?? candidate.effective_profile;
  const requestedProfile = isHarnessProfile(rawRequested)
    ? rawRequested
    : defaults.requestedProfile;
  const effectiveProfile = isHarnessProfile(rawEffective) ? rawEffective : requestedProfile;
  const toolNames = readStringArray(candidate.toolNames ?? candidate.tool_names) ?? [];
  const rawToolCount = readOptionalNonNegativeInt(
    candidate.modelFacingToolCount ?? candidate.model_facing_tool_count,
  );
  const modelFacingToolCount =
    rawToolCount !== undefined ? rawToolCount : toolNames.length > 0 ? toolNames.length : null;
  const toolSchemaBytes =
    readOptionalNonNegativeInt(candidate.toolSchemaBytes ?? candidate.tool_schema_bytes) ?? null;
  const rawProvider = candidate.provider;
  const provider =
    typeof rawProvider === "string" && rawProvider.trim().length > 0
      ? rawProvider.trim()
      : defaults.provider;
  const rawSandbox = candidate.sandboxMode ?? candidate.sandbox_mode;
  const sandboxMode =
    typeof rawSandbox === "string" && rawSandbox.trim().length > 0
      ? rawSandbox.trim()
      : defaults.sandboxMode;
  const rawFallback = candidate.fallbackReason ?? candidate.fallback_reason;
  const fallbackReason =
    rawFallback === null ? null : typeof rawFallback === "string" ? rawFallback : undefined;
  const rawVerified = candidate.verifiedMinimal ?? candidate.verified_minimal;
  const rawVerificationStatus = readVerificationStatus(
    candidate.verificationStatus ?? candidate.verification_status,
  );

  if (!defaults.allowVerifiedMinimal) {
    return makeExternalHarnessProfileStatus({
      requestedProfile,
      provider,
      ...(sandboxMode === undefined ? {} : { sandboxMode }),
      ...(fallbackReason === undefined ? {} : { fallbackReason }),
    });
  }

  return makeNativeHarnessProfileStatus({
    requestedProfile,
    effectiveProfile,
    modelFacingToolCount,
    toolNames,
    toolSchemaBytes,
    provider,
    ...(typeof rawVerified === "boolean" ? { verifiedMinimal: rawVerified } : {}),
    ...(rawVerificationStatus === undefined ? {} : { verificationStatus: rawVerificationStatus }),
    ...(sandboxMode === undefined ? {} : { sandboxMode }),
    ...(fallbackReason === undefined ? {} : { fallbackReason }),
  });
}
