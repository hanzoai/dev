import { describe, expect, it, vi } from "vite-plus/test";

import { canProbeLocalLoopbackServices } from "../components/local-ai/LocalAiManagerModal";
import { markEmbedded } from "./context";
import { readPrimaryEnvironmentTarget } from "../environments/primary/target";
import { loadWasmArrayBuffer } from "../terminal/ghostty/runtime";
import {
  buildDevSettingsHostUrl,
  DEV_SETTINGS_PATHS,
  DEV_SETTINGS_REDIRECTS,
  formatDevSettingsScopeLabel,
  isDevSettingsPath,
  normalizeDevSettingsPath,
  parseDevSettingsLocation,
  resolveDevSettingsPath,
  searchHostSettings,
  type DevSettingsExtraSection,
  type DevSettingsSearchItem,
} from "./DevSettings";

describe("DevSettings path helpers", () => {
  it("recognizes all built-in Hanzo Dev settings paths", () => {
    for (const p of [
      "/settings/general",
      "/settings/appearance",
      "/settings/chat",
      "/settings/diffs",
      "/settings/keybindings",
      "/settings/voice",
      "/settings/snap-shot",
      "/settings/providers",
      "/settings/usage",
      "/settings/threads",
      "/settings/browser",
      "/settings/devices",
      "/settings/scheduled-tasks",
      "/settings/projects",
      "/settings/source-control",
      "/settings/worktrees",
      "/settings/connections",
      "/settings/hanzo",
      "/settings/access",
      "/settings/secrets",
      "/settings/maintenance",
      "/settings/labs",
      "/settings/about",
      "/settings/archived",
      "/settings/diagnostics",
      "/settings/open-source-licenses",
    ]) {
      expect(DEV_SETTINGS_PATHS.has(p)).toBe(true);
      expect(isDevSettingsPath(p)).toBe(true);
      expect(isDevSettingsPath(`${p}/`)).toBe(true);
    }
    expect(isDevSettingsPath("/settings/billing")).toBe(false);
    expect(isDevSettingsPath("/chat")).toBe(false);
  });

  it("reconciles Storage, Integrations, and Beta legacy routes with explicit redirects (SET-09)", () => {
    expect(DEV_SETTINGS_REDIRECTS).toEqual({
      "/settings/storage": "/settings/maintenance",
      "/settings/beta": "/settings/labs",
      "/settings/integrations": "/settings/browser",
    });

    expect(resolveDevSettingsPath("/settings")).toEqual({
      kind: "builtin",
      path: "/settings/general",
      redirectedFrom: "/settings",
    });
    expect(resolveDevSettingsPath("/settings/storage")).toEqual({
      kind: "builtin",
      path: "/settings/maintenance",
      redirectedFrom: "/settings/storage",
    });
    expect(resolveDevSettingsPath("/settings/storage", undefined, "#storage-worktrees")).toEqual({
      kind: "builtin",
      path: "/settings/worktrees",
      redirectedFrom: "/settings/storage",
    });
    expect(resolveDevSettingsPath("/settings/beta")).toEqual({
      kind: "builtin",
      path: "/settings/labs",
      redirectedFrom: "/settings/beta",
    });
    expect(resolveDevSettingsPath("/settings/integrations")).toEqual({
      kind: "builtin",
      path: "/settings/browser",
      redirectedFrom: "/settings/integrations",
    });

    // When a host registers /settings/integrations as a custom extra section, host section wins.
    const hostExtras = new Set(["/settings/integrations", "/settings/billing"]);
    expect(resolveDevSettingsPath("/settings/integrations", hostExtras)).toEqual({
      kind: "extra",
      path: "/settings/integrations",
    });
  });

  it("distinguishes unknown settings paths from valid sections instead of masking them (SET-09)", () => {
    const extras = new Set(["/settings/account", "/settings/billing", "/settings/referrals"]);
    expect(resolveDevSettingsPath("/settings/does-not-exist", extras)).toEqual({
      kind: "unknown",
      path: "/settings/does-not-exist",
    });
    expect(resolveDevSettingsPath("/settings/legacy/removed/", extras)).toEqual({
      kind: "unknown",
      path: "/settings/legacy/removed",
    });
    // Backwards-compatible normalizer still returns /settings/general for unknown paths
    // while honoring legacy redirects.
    expect(normalizeDevSettingsPath("/settings", extras)).toBe("/settings/general");
    expect(normalizeDevSettingsPath("/settings/", extras)).toBe("/settings/general");
    expect(normalizeDevSettingsPath("/settings/storage", extras)).toBe("/settings/maintenance");
    expect(normalizeDevSettingsPath("/settings/beta", extras)).toBe("/settings/labs");
    expect(normalizeDevSettingsPath("/settings/appearance/", extras)).toBe("/settings/appearance");
    expect(normalizeDevSettingsPath("/settings/billing?org=hanzo", extras)).toBe(
      "/settings/billing",
    );
    expect(normalizeDevSettingsPath("/settings/unknown", extras)).toBe("/settings/general");
  });

  it("parses and builds host URLs preserving scope and host query parameters plus hashes (SET-02 & SET-07)", () => {
    expect(
      parseDevSettingsLocation(
        "/settings/threads?project=repo-a&machine=env-1&org=acme#default-model",
      ),
    ).toEqual({
      pathname: "/settings/threads",
      search: "?project=repo-a&machine=env-1&org=acme",
      hash: "#default-model",
    });

    expect(
      parseDevSettingsLocation("/settings/billing/", "?org=acme", "host-billing-invoices"),
    ).toEqual({
      pathname: "/settings/billing",
      search: "?org=acme",
      hash: "#host-billing-invoices",
    });

    // Preserves non-scope host params (`org`) while updating scope params (`project`, `machine`, `checkout`).
    expect(
      buildDevSettingsHostUrl("/settings/worktrees", {
        currentSearch: "?org=acme&project=old&machine=env-1",
        scopeSearch: { project: "new-proj", machine: "env-2" },
        hash: "storage-worktrees",
      }),
    ).toBe("/settings/worktrees?org=acme&project=new-proj&machine=env-2#storage-worktrees");

    // Clearing scope keys keeps host `org` intact without stale scope params.
    expect(
      buildDevSettingsHostUrl("/settings/threads", {
        currentSearch: "?org=acme&project=old&machine=env-1&checkout=wt-1",
        scopeSearch: {},
        hash: "",
      }),
    ).toBe("/settings/threads?org=acme");

    // Idempotent canonical URLs prevent navigation loops and duplicate history entries.
    const urlA = buildDevSettingsHostUrl("/settings/providers", {
      currentSearch: "?org=acme&machine=env-1",
      scopeSearch: { machine: "env-1" },
      hash: "",
    });
    const urlB = buildDevSettingsHostUrl(urlA, {
      currentSearch: "?org=acme&machine=env-1",
      scopeSearch: { machine: "env-1" },
      hash: "",
    });
    expect(urlA).toBe("/settings/providers?org=acme&machine=env-1");
    expect(urlB).toBe(urlA);
  });
});

describe("DevSettings host search indexing (SET-05 & SET-10)", () => {
  const extraSections: readonly DevSettingsExtraSection[] = [
    {
      path: "/settings/account",
      label: "Account",
      group: "Account",
      scope: "account",
      searchTerms: ["profile", "email", "sign out"],
      searchItems: [
        {
          id: "host-account-organizations",
          title: "Organizations",
          scope: "organization",
          searchTerms: ["switch org", "workspace", "team"],
        },
        {
          id: "host-account-wallet",
          title: "Payout wallet",
          scope: "account",
          searchTerms: ["web3", "evm", "solana", "metamask"],
        },
      ],
      render: () => null,
    },
    {
      path: "/settings/billing",
      label: "Billing",
      group: "Account",
      scope: "organization",
      searchTerms: ["plan", "credits", "stripe"],
      searchItems: [
        {
          id: "host-billing-invoices",
          title: "Invoices & receipts",
          searchTerms: ["payment", "statements", "billing portal"],
        },
      ],
      render: () => null,
    },
    {
      path: "/settings/machines",
      label: "Linked machines",
      group: "Connections",
      scope: "organization",
      searchTerms: ["sources", "desktop", "mac", "link"],
      render: () => null,
    },
  ];

  const extraSearchItems: readonly DevSettingsSearchItem[] = [
    {
      id: "host-usage-reset",
      title: "Weekly usage reset",
      path: "/settings/usage",
      sectionLabel: "Usage",
      scope: "organization",
      searchTerms: ["free reset", "quota", "limits"],
    },
    {
      id: "host-providers-default-model",
      title: "Default cloud model",
      path: "/settings/providers",
      sectionLabel: "Providers",
      scope: "account",
      searchTerms: ["model", "reasoning effort", "approval"],
    },
  ];

  it("formats product-neutral scope labels with optional host detail", () => {
    expect(formatDevSettingsScopeLabel("account")).toBe("Account");
    expect(formatDevSettingsScopeLabel("organization", { organization: "acme" })).toBe(
      "Organization · acme",
    );
    expect(formatDevSettingsScopeLabel("account", { account: "Account" })).toBe("Account");
    expect(formatDevSettingsScopeLabel(null)).toBeNull();
  });

  it("indexes individual host settings with section + scope context and targetId", () => {
    const scopeLabels = { organization: "acme", account: "z@hanzo.ai" };

    const invoiceHits = searchHostSettings(
      "invoices",
      extraSections,
      extraSearchItems,
      scopeLabels,
    );
    expect(invoiceHits[0]).toMatchObject({
      kind: "item",
      id: "host-billing-invoices",
      title: "Invoices & receipts",
      path: "/settings/billing",
      targetId: "host-billing-invoices",
      sectionLabel: "Billing",
      scope: "organization",
      scopeLabel: "Organization · acme",
      isExtraSection: true,
    });

    const usageHits = searchHostSettings(
      "weekly reset",
      extraSections,
      extraSearchItems,
      scopeLabels,
    );
    expect(usageHits[0]).toMatchObject({
      kind: "item",
      id: "host-usage-reset",
      title: "Weekly usage reset",
      path: "/settings/usage",
      targetId: "host-usage-reset",
      sectionLabel: "Usage",
      scopeLabel: "Organization · acme",
      isExtraSection: false,
    });

    const modelHits = searchHostSettings(
      "default cloud model",
      extraSections,
      extraSearchItems,
      scopeLabels,
    );
    expect(modelHits[0]).toMatchObject({
      kind: "item",
      id: "host-providers-default-model",
      path: "/settings/providers",
      targetId: "host-providers-default-model",
      sectionLabel: "Providers",
      scopeLabel: "Account · z@hanzo.ai",
      isExtraSection: false,
    });

    const machineHits = searchHostSettings(
      "linked machines",
      extraSections,
      extraSearchItems,
      scopeLabels,
    );
    expect(machineHits[0]).toMatchObject({
      kind: "section",
      path: "/settings/machines",
      title: "Linked machines",
      isExtraSection: true,
    });
  });
});

describe("Live web Settings QA regressions (D1, D2, D4a, D4c, D7)", () => {
  it("D4a: disables local loopback daemon probes on public HTTPS web origins while allowing localhost and desktop", () => {
    expect(
      canProbeLocalLoopbackServices({ protocol: "https:", hostname: "hanzo.app" }, false),
    ).toBe(false);
    expect(
      canProbeLocalLoopbackServices({ protocol: "https:", hostname: "studio.hanzo.ai" }, false),
    ).toBe(false);
    expect(canProbeLocalLoopbackServices({ protocol: "http:", hostname: "localhost" }, false)).toBe(
      true,
    );
    expect(canProbeLocalLoopbackServices({ protocol: "http:", hostname: "127.0.0.1" }, false)).toBe(
      true,
    );
    expect(canProbeLocalLoopbackServices({ protocol: "https:", hostname: "hanzo.app" }, true)).toBe(
      true,
    );
  });

  it("D4c: readPrimaryEnvironmentTarget returns null when embedded so public web Settings never opens wss://<origin>/ws", () => {
    markEmbedded();
    expect(readPrimaryEnvironmentTarget()).toBeNull();
  });

  it("D2: Ghostty WASM loader decodes data:application/wasm;base64 URIs in JS without calling fetch()", async () => {
    const fetchSpy = vi.spyOn(globalThis, "fetch");
    try {
      // Minimal valid WASM binary header (\0asm\1\0\0\0) base64-encoded.
      const buf = await loadWasmArrayBuffer(
        "data:application/wasm;base64,AGFzbQEAAA==",
        "test-wasm",
      );
      expect(Array.from(new Uint8Array(buf))).toEqual([0x00, 0x61, 0x73, 0x6d, 0x01, 0x00, 0x00]);
      expect(fetchSpy).not.toHaveBeenCalled();
    } finally {
      fetchSpy.mockRestore();
    }
  });
});
