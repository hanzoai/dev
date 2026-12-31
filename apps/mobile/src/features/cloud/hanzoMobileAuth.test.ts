import { afterEach, describe, expect, it, vi } from "vite-plus/test";

const secureStoreState = new Map<string, string>();

vi.mock("expo-secure-store", () => ({
  getItemAsync: vi.fn(async (key: string) => secureStoreState.get(key) ?? null),
  setItemAsync: vi.fn(async (key: string, value: string) => {
    secureStoreState.set(key, value);
  }),
  deleteItemAsync: vi.fn(async (key: string) => {
    secureStoreState.delete(key);
  }),
}));

vi.mock("expo-linking", () => ({
  createURL: (path: string) => `hanzodev://${path.replace(/^\/+/u, "")}`,
  addEventListener: vi.fn(() => ({ remove: vi.fn() })),
}));

vi.mock("expo-web-browser", () => ({
  maybeCompleteAuthSession: vi.fn(),
  openAuthSessionAsync: vi.fn(),
}));

import { shouldHandleAppLink } from "../../lib/appLinking";
import { hanzoMobileAuthStore, type HanzoIamAccount } from "./hanzoMobileAuth";

function makeAccount(overrides: Partial<HanzoIamAccount> = {}): HanzoIamAccount {
  return {
    id: "hanzo/z",
    brand: "hanzo",
    issuer: "https://hanzo.id",
    clientId: "hanzo-app-client-id",
    accessToken: "mob_tok_123",
    refreshToken: "mob_ref_123",
    expiresAt: null,
    subject: "z",
    owner: "hanzo",
    email: "z@hanzo.ai",
    displayName: "Z Mobile",
    avatarUrl: null,
    organizations: [
      { id: "hanzo", name: "hanzo", displayName: "Hanzo AI" },
      { id: "lux", name: "lux", displayName: "Lux Network" },
    ],
    ...overrides,
  };
}

describe("hanzoMobileAuthStore & deep-link routing", () => {
  const originalFetch = globalThis.fetch;

  afterEach(() => {
    secureStoreState.clear();
    hanzoMobileAuthStore.resetForTesting();
    globalThis.fetch = originalFetch;
    vi.clearAllMocks();
  });

  it("persists X-Org-Id across SecureStore hydration and account switches", async () => {
    globalThis.fetch = vi.fn(async () => new Response("[]", { status: 200 })) as typeof fetch;

    hanzoMobileAuthStore.resetForTesting({
      activeAccount: makeAccount(),
      accounts: [
        makeAccount(),
        makeAccount({ id: "zoo/labs", brand: "zoo", owner: "zoo", accessToken: "zoo_tok" }),
      ],
    });

    expect(hanzoMobileAuthStore.getSnapshot().activeOrgId).toBe("hanzo");
    expect(hanzoMobileAuthStore.getApiHeaders()["X-Org-Id"]).toBe("hanzo");

    await hanzoMobileAuthStore.switchOrganization("lux");
    expect(hanzoMobileAuthStore.getSnapshot().activeOrgId).toBe("lux");
    expect(hanzoMobileAuthStore.getApiHeaders()["X-Org-Id"]).toBe("lux");
    expect(secureStoreState.get("hanzo.dev.iam.vault.v1")).toContain('"activeOrgId":"lux"');

    await hanzoMobileAuthStore.switchAccount("zoo/labs");
    // Nothing was chosen for this account and `owner` is no default: none is stated.
    expect(hanzoMobileAuthStore.getSnapshot().activeOrgId).toBeNull();
    expect(hanzoMobileAuthStore.getApiHeaders()).not.toHaveProperty("X-Org-Id");

    await hanzoMobileAuthStore.switchAccount("hanzo/z");
    expect(hanzoMobileAuthStore.getSnapshot().activeOrgId).toBe("lux");
  });

  it("exchanges PKCE authorization code from hanzo://oauth/callback deep link", async () => {
    globalThis.fetch = vi.fn(async (input) => {
      const url = String(input);
      if (url.includes("/oauth/token")) {
        return new Response(
          JSON.stringify({
            access_token: "mob_exchanged_tok",
            refresh_token: "mob_exchanged_ref",
            expires_in: 3600,
          }),
          { status: 200, headers: { "Content-Type": "application/json" } },
        );
      }
      if (url.includes("/userinfo")) {
        return new Response(JSON.stringify({ sub: "z", owner: "hanzo", email: "z@hanzo.ai" }), {
          status: 200,
          headers: { "Content-Type": "application/json" },
        });
      }
      return new Response("[]", { status: 200, headers: { "Content-Type": "application/json" } });
    }) as typeof fetch;

    hanzoMobileAuthStore.resetForTesting({
      pendingPkce: {
        state: "state_xyz",
        verifier: "verifier_1234567890",
        redirectUri: "hanzodev://oauth/callback",
        brandId: "hanzo",
        issuer: "https://hanzo.id",
        clientId: "hanzo-app-client-id",
      },
    });

    const consumed = await hanzoMobileAuthStore.handleDeepLinkCallback(
      "hanzo://oauth/callback?code=code_abc&state=state_xyz",
    );
    expect(consumed).toBe(true);
    expect(hanzoMobileAuthStore.getSnapshot().activeAccount?.id).toBe("hanzo/z");
    expect(hanzoMobileAuthStore.getSnapshot().activeAccount?.accessToken).toBe("mob_exchanged_tok");
  });

  it("filters OAuth callbacks out of React Navigation wildcard routing while preserving app links", () => {
    expect(shouldHandleAppLink("hanzo://oauth/callback?code=123&state=abc", true)).toBe(false);
    expect(shouldHandleAppLink("hanzodev://oauth/callback?code=123&state=abc", true)).toBe(false);
    expect(shouldHandleAppLink("hanzo://", true)).toBe(false);
    expect(shouldHandleAppLink("hanzo://settings/auth", true)).toBe(true);
    expect(shouldHandleAppLink("hanzodev://settings/auth", true)).toBe(true);
  });

  it("revokes refresh tokens on signOut/signOutAll and clears spent sessions on 401 refresh", async () => {
    const revokes: Array<string> = [];
    globalThis.fetch = vi.fn(async (input: RequestInfo | URL, init?: RequestInit) => {
      const url = String(input);
      if (url.endsWith("/.well-known/openid-configuration")) {
        return Response.json({
          issuer: "https://mob-auth.example",
          token_endpoint: "https://mob-auth.example/v1/iam/oauth/token",
          userinfo_endpoint: "https://mob-auth.example/v1/iam/oauth/userinfo",
          revocation_endpoint: "https://mob-auth.example/v1/iam/oauth/revoke",
        });
      }
      if (url.endsWith("/v1/iam/oauth/revoke")) {
        revokes.push(new URLSearchParams(String(init?.body ?? "")).get("token") ?? "");
        return new Response("", { status: 200 });
      }
      if (url.endsWith("/v1/iam/oauth/token")) {
        return new Response("invalid_grant", { status: 401 });
      }
      return new Response("[]", { status: 200 });
    }) as typeof fetch;

    hanzoMobileAuthStore.resetForTesting({
      activeAccount: makeAccount({
        issuer: "https://mob-auth.example",
        refreshToken: "mob_ref_1",
      }),
      accounts: [
        makeAccount({ issuer: "https://mob-auth.example", refreshToken: "mob_ref_1" }),
        makeAccount({
          id: "lux/z",
          brand: "lux",
          owner: "lux",
          issuer: "https://mob-auth.example",
          refreshToken: "mob_ref_2",
        }),
      ],
    });

    await hanzoMobileAuthStore.signOut();
    expect(revokes).toEqual(["mob_ref_1"]);
    expect(hanzoMobileAuthStore.getSnapshot().activeAccount?.id).toBe("lux/z");

    await hanzoMobileAuthStore.signOutAll();
    expect(revokes).toEqual(["mob_ref_1", "mob_ref_2"]);
    expect(hanzoMobileAuthStore.getSnapshot().accounts).toHaveLength(0);
    expect(secureStoreState.get("hanzo.dev.iam.vault.v1")).toBeUndefined();

    hanzoMobileAuthStore.resetForTesting({
      activeAccount: makeAccount({
        issuer: "https://mob-auth.example",
        refreshToken: "mob_ref_spent",
        expiresAt: 1_000,
      }),
    });
    expect(await hanzoMobileAuthStore.getToken()).toBeNull();
    expect(hanzoMobileAuthStore.getSnapshot().activeAccount).toBeNull();
  });
});
