import * as Schema from "effect/Schema";
import { describe, expect, it } from "vite-plus/test";
import {
  DEFAULT_HARNESS_PROFILE,
  HARNESS_PROFILE_OPTIONS,
  HarnessProfile,
  HarnessProfileStatus,
  HarnessVerificationStatus,
  isHarnessProfile,
  isVerifiedMinimalHarnessStatus,
  makeExternalHarnessProfileStatus,
  makeNativeHarnessProfileStatus,
  parseHarnessProfileStatusFromRuntime,
} from "./harnessProfile.ts";
import { HanzoGenSettings, HanzoSettings } from "./settings.ts";

const decodeHarnessProfile = Schema.decodeSync(HarnessProfile);
const decodeUnknownHarnessProfile = Schema.decodeUnknownSync(HarnessProfile);
const decodeHarnessVerificationStatus = Schema.decodeSync(HarnessVerificationStatus);
const decodeHarnessProfileStatus = Schema.decodeSync(HarnessProfileStatus);

describe("HarnessProfile contracts", () => {
  it("defaults to structured and validates profile & verification literals", () => {
    expect(DEFAULT_HARNESS_PROFILE).toBe("structured");
    expect(isHarnessProfile("minimal")).toBe(true);
    expect(isHarnessProfile("shell-only")).toBe(false);
    expect(decodeHarnessProfile("minimal")).toBe("minimal");
    expect(decodeHarnessProfile("adaptive")).toBe("adaptive");
    expect(decodeHarnessProfile("structured")).toBe("structured");
    expect(() => decodeUnknownHarnessProfile("shell-only")).toThrow();

    expect(decodeHarnessVerificationStatus("verified-minimal")).toBe("verified-minimal");
    expect(decodeHarnessVerificationStatus("structured")).toBe("structured");
    expect(decodeHarnessVerificationStatus("external-unverified")).toBe("external-unverified");
  });

  it("validates verified minimal only when effectiveProfile is minimal and exactly 1 tool is proven", () => {
    const verified = makeNativeHarnessProfileStatus({
      requestedProfile: "minimal",
      effectiveProfile: "minimal",
      modelFacingToolCount: 1,
      toolNames: ["shell"],
      toolSchemaBytes: 248,
      verifiedMinimal: true,
      verificationStatus: "verified-minimal",
      provider: "hanzoGen",
      sandboxMode: "workspace-write",
    });
    expect(decodeHarnessProfileStatus(verified)).toEqual(verified);
    expect(isVerifiedMinimalHarnessStatus(verified)).toBe(true);
    expect(verified.verifiedMinimal).toBe(true);
    expect(verified.verificationStatus).toBe("verified-minimal");

    // Claiming verifiedMinimal with >1 tool fails closed.
    const multiToolClaim = makeNativeHarnessProfileStatus({
      requestedProfile: "minimal",
      effectiveProfile: "minimal",
      modelFacingToolCount: 3,
      toolNames: ["shell", "read_file", "edit_file"],
      toolSchemaBytes: 1800,
      verifiedMinimal: true,
      verificationStatus: "verified-minimal",
      provider: "hanzoGen",
    });
    expect(multiToolClaim.verifiedMinimal).toBe(false);
    expect(multiToolClaim.verificationStatus).toBe("external-unverified");
    expect(isVerifiedMinimalHarnessStatus(multiToolClaim)).toBe(false);

    // Claiming verifiedMinimal with a single non-shell tool fails closed.
    const nonShellToolClaim = makeNativeHarnessProfileStatus({
      requestedProfile: "minimal",
      effectiveProfile: "minimal",
      modelFacingToolCount: 1,
      toolNames: ["read_file"],
      toolSchemaBytes: 248,
      verifiedMinimal: true,
      verificationStatus: "verified-minimal",
      provider: "hanzoGen",
    });
    expect(nonShellToolClaim.verifiedMinimal).toBe(false);
    expect(nonShellToolClaim.verificationStatus).toBe("external-unverified");
    expect(isVerifiedMinimalHarnessStatus(nonShellToolClaim)).toBe(false);

    // Other platform shell tool names verify cleanly.
    for (const shellTool of ["exec", "zsh", "bash", "powershell", "pwsh", "cmd"]) {
      const status = makeNativeHarnessProfileStatus({
        requestedProfile: "minimal",
        effectiveProfile: "minimal",
        modelFacingToolCount: 1,
        toolNames: [shellTool],
        toolSchemaBytes: 248,
        verifiedMinimal: true,
        verificationStatus: "verified-minimal",
        provider: "hanzoGen",
      });
      expect(status.verifiedMinimal).toBe(true);
      expect(status.verificationStatus).toBe("verified-minimal");
    }

    // Claiming verifiedMinimal with unknown tool count fails closed.
    const unknownCountClaim = makeNativeHarnessProfileStatus({
      requestedProfile: "minimal",
      effectiveProfile: "minimal",
      modelFacingToolCount: null,
      toolNames: [],
      verifiedMinimal: true,
      verificationStatus: "verified-minimal",
      provider: "hanzoGen",
    });
    expect(unknownCountClaim.verifiedMinimal).toBe(false);
    expect(unknownCountClaim.verificationStatus).toBe("external-unverified");
  });

  it("always classifies external providers as external-unverified", () => {
    const external = makeExternalHarnessProfileStatus({
      requestedProfile: "structured",
      provider: "acpRegistry",
      sandboxMode: "workspace-write",
    });
    expect(external).toEqual({
      requestedProfile: "structured",
      effectiveProfile: "structured",
      modelFacingToolCount: null,
      toolNames: [],
      toolSchemaBytes: null,
      verifiedMinimal: false,
      verificationStatus: "external-unverified",
      provider: "acpRegistry",
      sandboxMode: "workspace-write",
    });
    expect(isVerifiedMinimalHarnessStatus(external)).toBe(false);
  });

  it("parses camelCase and Rust snake_case runtime manifests while enforcing fail-closed verification", () => {
    const snakeCase = parseHarnessProfileStatusFromRuntime(
      {
        harness_status: {
          requested_profile: "minimal",
          effective_profile: "minimal",
          model_facing_tool_count: 1,
          tool_names: ["shell"],
          tool_schema_bytes: 312,
          verified_minimal: true,
          verification_status: "verified-minimal",
          provider: "hanzo-gen",
          sandbox_mode: "workspace-write",
          fallback_reason: null,
        },
      },
      {
        requestedProfile: "minimal",
        provider: "hanzoGen",
        sandboxMode: "read-only",
        allowVerifiedMinimal: true,
      },
    );
    expect(snakeCase).toEqual({
      requestedProfile: "minimal",
      effectiveProfile: "minimal",
      modelFacingToolCount: 1,
      toolNames: ["shell"],
      toolSchemaBytes: 312,
      verifiedMinimal: true,
      verificationStatus: "verified-minimal",
      provider: "hanzo-gen",
      sandboxMode: "workspace-write",
      fallbackReason: null,
    });

    // External providers can never claim verified-minimal even if a wire payload says so.
    const spoofedExternal = parseHarnessProfileStatusFromRuntime(
      {
        requestedProfile: "minimal",
        effectiveProfile: "minimal",
        modelFacingToolCount: 1,
        toolNames: ["shell"],
        verifiedMinimal: true,
        verificationStatus: "verified-minimal",
      },
      {
        requestedProfile: "minimal",
        provider: "codex",
        allowVerifiedMinimal: false,
      },
    );
    expect(spoofedExternal).toMatchObject({
      verifiedMinimal: false,
      verificationStatus: "external-unverified",
      modelFacingToolCount: null,
      toolNames: [],
    });
  });
});

const decodeHanzoSettings = Schema.decodeSync(HanzoSettings);
const decodeHanzoGenSettings = Schema.decodeSync(HanzoGenSettings);

describe("HanzoSettings and HanzoGenSettings harnessProfile", () => {
  it("defaults to structured and accepts minimal or adaptive profiles", () => {
    expect(HARNESS_PROFILE_OPTIONS.map((option) => option.value)).toEqual([
      "structured",
      "adaptive",
      "minimal",
    ]);
    expect(decodeHanzoSettings({}).harnessProfile).toBe("structured");
    expect(decodeHanzoGenSettings({}).harnessProfile).toBe("structured");
    expect(decodeHanzoSettings({ harnessProfile: "minimal" }).harnessProfile).toBe("minimal");
    expect(decodeHanzoGenSettings({ harnessProfile: "adaptive" }).harnessProfile).toBe("adaptive");
  });
});
