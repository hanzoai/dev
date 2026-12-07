import { ProviderDriverKind } from "@hanzo/dev-contracts";
import { describe, expect, it } from "vite-plus/test";

import {
  isQwenModel,
  isZooZenModel,
  resolveProviderInstanceAcpRegistryIconUrl,
} from "./ProviderInstanceIcon";

describe("brand model icon matchers", () => {
  it("matches filesystem-path Qwen4 local models, linked-device Qwen models, and Zoo Zen models", () => {
    expect(isQwenModel("/Users/a/.hanzo/models/Qwen4-35B-A3B-3bit-text")).toBe(true);
    expect(isQwenModel("device:mac-1:lmstudio:/Users/a/.hanzo/models/Qwen4-35B-A3B-3bit-text")).toBe(
      true,
    );
    expect(isQwenModel("qwen/qwen4-35b-a3b")).toBe(true);
    expect(isQwenModel("claude-opus-4-6")).toBe(false);
    expect(isZooZenModel("zenlm/zen-nano-0.6b")).toBe(true);
    expect(isZooZenModel("device:mac-1:lmstudio:zenlm/zen-nano-0.6b")).toBe(true);
    expect(isZooZenModel("zen7")).toBe(true);
  });
});

describe("resolveProviderInstanceAcpRegistryIconUrl", () => {
  it("uses allowlisted catalog metadata and rejects untrusted overrides", () => {
    expect(
      resolveProviderInstanceAcpRegistryIconUrl({
        driverKind: ProviderDriverKind.make("acpRegistry"),
        agentId: "kilo",
        iconUrl: "https://cdn.agentclientprotocol.com/registry/icons/kilo.svg",
      }),
    ).toBe("https://cdn.agentclientprotocol.com/registry/icons/kilo.svg");
    expect(
      resolveProviderInstanceAcpRegistryIconUrl({
        driverKind: ProviderDriverKind.make("acpRegistry"),
        agentId: "generic-agent",
        iconUrl: "https://example.com/not-official.svg",
      }),
    ).toBe("https://cdn.agentclientprotocol.com/registry/v1/latest/generic-agent.svg");
  });
});
