import {
  buildHanzoIamAccountFromTokens,
  EMPTY_HANZO_IAM_VAULT,
  HANZO_IAM_VAULT_STORAGE_KEY,
  type HanzoIamAccount,
  upsertHanzoIamVaultAccount,
} from "@hanzo/dev-shared/hanzoIamAuth";
import { afterEach, beforeEach, describe, expect, it, vi } from "vite-plus/test";

import { HanzoWebAuthController } from "./hanzoWebAuth";

function sampleAccount(overrides: Partial<HanzoIamAccount> = {}): HanzoIamAccount {
  return {
    id: "hanzo/z",
    brand: "hanzo",
    issuer: "https://hanzo.id",
    clientId: "hanzo-dev-client-id",
    accessToken: "tok_hanzo_123",
    refreshToken: "ref_hanzo_123",
    expiresAt: null,
    subject: "z",
    owner: "hanzo",
    email: "z@hanzo.ai",
    displayName: "Z",
    avatarUrl: null,
    organizations: [
      { id: "hanzo", name: "hanzo", displayName: "Hanzo AI" },
      { id: "lux", name: "lux", displayName: "Lux Network" },
    ],
    ...overrides,
  };
}

describe("HanzoWebAuthController snapshot stability", () => {
  it("returns referentially stable organizations and accounts snapshots when signed out", () => {
    const controller = new HanzoWebAuthController();
    controller.resetForTesting();

    expect(Object.is(controller.accounts, controller.accounts)).toBe(true);
    expect(Object.is(controller.organizations, controller.organizations)).toBe(true);
    expect(controller.organizations).toHaveLength(0);
  });

  it("caches fallback organizations per active account for useSyncExternalStore", () => {
    const controller = new HanzoWebAuthController();
    const account = buildHanzoIamAccountFromTokens({
      issuer: "https://hanzo.id",
      clientId: "hanzo-app",
      accessToken: "tok_test_123",
      refreshToken: null,
      userinfo: {
        sub: "alice",
        owner: "hanzo",
        name: "alice",
        displayName: "Alice",
        email: "alice@hanzo.ai",
      },
    });
    controller.resetForTesting(upsertHanzoIamVaultAccount(EMPTY_HANZO_IAM_VAULT, account, true));

    const first = controller.organizations;
    const second = controller.organizations;
    expect(Object.is(first, second)).toBe(true);
    expect(first.length).toBeGreaterThan(0);
  });
});

describe("HanzoWebAuthController IAM, Org Switcher & Local AI guard", () => {
  const originalFetch = globalThis.fetch;
  const originalWindow = globalThis.window;

  beforeEach(() => {
    const storage = new Map<string, string>();
    const session = new Map<string, string>();
    const mockStorage: Storage = {
      get length() {
        return storage.size;
      },
      clear: () => storage.clear(),
      getItem: (key) => storage.get(key) ?? null,
      key: (index) => [...storage.keys()][index] ?? null,
      removeItem: (key) => {
        storage.delete(key);
      },
      setItem: (key, value) => {
        storage.set(key, value);
      },
    };
    const mockSessionStorage: Storage = {
      get length() {
        return session.size;
      },
      clear: () => session.clear(),
      getItem: (key) => session.get(key) ?? null,
      key: (index) => [...session.keys()][index] ?? null,
      removeItem: (key) => {
        session.delete(key);
      },
      setItem: (key, value) => {
        session.set(key, value);
      },
    };
    Object.defineProperty(globalThis, "window", {
      configurable: true,
      writable: true,
      value: {
        location: {
          href: "http://127.0.0.1:5733/",
          origin: "http://127.0.0.1:5733",
          assign: vi.fn(),
        },
        history: { replaceState: vi.fn() },
        localStorage: mockStorage,
        sessionStorage: mockSessionStorage,
        open: vi.fn(),
      },
    });
  });

  afterEach(() => {
    globalThis.fetch = originalFetch;
    Object.defineProperty(globalThis, "window", {
      configurable: true,
      writable: true,
      value: originalWindow,
    });
    vi.restoreAllMocks();
  });

  it("persists active X-Org-Id per account and holds no tokens in any desktop store", async () => {
    (globalThis.window as unknown as { desktopBridge?: object }).desktopBridge = {};

    // Seed a legacy plaintext localStorage entry to ensure desktop mode purges it
    window.localStorage.setItem(HANZO_IAM_VAULT_STORAGE_KEY, '{"accounts":[{"id":"legacy"}]}');
    globalThis.fetch = vi.fn(async () => new Response("{}", { status: 404 })) as typeof fetch;

    const controller = new HanzoWebAuthController();
    controller.resetForTesting({
      activeAccountId: "hanzo/z",
      accounts: [
        sampleAccount(),
        sampleAccount({
          id: "zoo/research",
          brand: "zoo",
          owner: "zoo",
          accessToken: "tok_zoo_456",
        }),
      ],
      activeOrgId: "hanzo",
      orgByAccountId: { "hanzo/z": "hanzo", "zoo/research": "zoo" },
    });

    expect(controller.activeOrgId).toBe("hanzo");
    expect(controller.getApiHeaders()).toEqual({
      Accept: "application/json",
      Authorization: "Bearer tok_hanzo_123",
      "X-Org-Id": "hanzo",
    });

    controller.switchOrganization("lux");
    expect(controller.activeOrgId).toBe("lux");
    expect(controller.getApiHeaders()["X-Org-Id"]).toBe("lux");
    expect(window.localStorage.getItem(HANZO_IAM_VAULT_STORAGE_KEY)).toBeNull();
    expect(window.sessionStorage.getItem(HANZO_IAM_VAULT_STORAGE_KEY)).toBeNull();

    controller.switchAccount("zoo/research");
    expect(controller.activeOrgId).toBe("zoo");
    controller.switchAccount("hanzo/z");
    expect(controller.activeOrgId).toBe("lux");

    await controller.signOut();
    await controller.signOut();
    expect(window.localStorage.getItem(HANZO_IAM_VAULT_STORAGE_KEY)).toBeNull();
    expect(window.sessionStorage.getItem(HANZO_IAM_VAULT_STORAGE_KEY)).toBeNull();
  });

  it("completes desktop PKCE sign-in from hanzo://oauth/callback and hanzodev://oauth/callback deep links", async () => {
    const launchedUrls: string[] = [];
    const openExternal = vi.fn(async (url: string) => {
      launchedUrls.push(url);
      return true;
    });
    (
      globalThis.window as unknown as {
        desktopBridge?: { openExternal: (url: string) => Promise<boolean> };
      }
    ).desktopBridge = { openExternal };

    globalThis.fetch = vi.fn(async (input) => {
      const url = String(input);
      if (url.includes("/oauth/token")) {
        return new Response(
          JSON.stringify({
            access_token: "tok_pkce_desktop",
            refresh_token: "ref_pkce_desktop",
            expires_in: 3600,
          }),
          { status: 200, headers: { "Content-Type": "application/json" } },
        );
      }
      if (url.includes("/userinfo")) {
        return new Response(
          JSON.stringify({
            sub: "z",
            owner: "hanzo",
            displayName: "Z Desktop",
            email: "z@hanzo.ai",
          }),
          { status: 200, headers: { "Content-Type": "application/json" } },
        );
      }
      return new Response("[]", { status: 200, headers: { "Content-Type": "application/json" } });
    }) as typeof fetch;

    const controller = new HanzoWebAuthController();
    controller.resetForTesting();
    await controller.startOAuthSignIn({ brandId: "hanzo" });

    expect(launchedUrls).toHaveLength(1);
    const launchedUrl = new URL(launchedUrls[0]!);
    expect(launchedUrl.searchParams.get("redirect_uri")).toBe("hanzodev://oauth/callback");
    const state = launchedUrl.searchParams.get("state")!;

    const handled = await controller.handleDeepLinkCallback(
      `hanzo://oauth/callback?code=auth_code_999&state=${encodeURIComponent(state)}`,
    );
    expect(handled).toBe(true);
    expect(controller.activeAccount?.id).toBe("hanzo/z");
    expect(controller.activeAccount?.accessToken).toBe("tok_pkce_desktop");
  });

  it("adopts the machine identity, keeps its tokens out of client storage, and never spends its refresh token", async () => {
    const shared = sampleAccount({
      id: "admin/z",
      owner: "admin",
      accessToken: "tok_machine",
      refreshToken: "ref_machine",
      expiresAt: 1_000,
    });
    const requests: string[] = [];
    globalThis.fetch = (async (input: RequestInfo | URL, init?: RequestInit) => {
      const url = String(input);
      requests.push(`${init?.method ?? "GET"} ${new URL(url).pathname}`);
      if (url.endsWith("/v1/hanzo/identities")) {
        return new Response(JSON.stringify({ activeAccountId: "admin/z", accounts: [shared] }), {
          status: 200,
        });
      }
      return new Response("[]", { status: 200 });
    }) as typeof fetch;

    const controller = new HanzoWebAuthController();
    controller.resetForTesting(
      upsertHanzoIamVaultAccount(EMPTY_HANZO_IAM_VAULT, sampleAccount(), true),
    );
    await controller.syncLocalCliIdentities();

    expect(controller.activeAccount?.id).toBe("admin/z");
    expect(controller.accounts.map((account) => account.id)).toEqual(["admin/z"]);
    expect(globalThis.window.localStorage.getItem(HANZO_IAM_VAULT_STORAGE_KEY)).toBeNull();
    expect(JSON.stringify(Object.entries(globalThis.window.localStorage))).not.toContain(
      "tok_machine",
    );

    await controller.getToken();
    expect(requests.some((request) => request.includes("/oauth/token"))).toBe(false);
  });

  it("deduplicates concurrent refreshes, clears spent credentials, and revokes on standalone signOut", async () => {
    const calls: Array<{ url: string; body: string }> = [];
    let refreshMode: "ok" | "spent" = "ok";
    const freshJwt = `${Buffer.from(JSON.stringify({ alg: "RS256" })).toString("base64url")}.${Buffer.from(
      JSON.stringify({
        owner: "hanzo",
        name: "z",
        sub: "z",
        exp: 4_102_444_800,
      }),
    ).toString("base64url")}.sig`;

    globalThis.fetch = vi.fn(async (input: RequestInfo | URL, init?: RequestInit) => {
      const url = String(input);
      if (url.endsWith("/.well-known/openid-configuration")) {
        return Response.json({
          issuer: "https://web-auth.example",
          token_endpoint: "https://web-auth.example/v1/iam/oauth/token",
          userinfo_endpoint: "https://web-auth.example/v1/iam/oauth/userinfo",
          revocation_endpoint: "https://web-auth.example/v1/iam/oauth/revoke",
        });
      }
      calls.push({ url, body: String(init?.body ?? "") });
      if (url.endsWith("/v1/iam/oauth/token")) {
        if (refreshMode === "spent") {
          return new Response("invalid_grant", { status: 400 });
        }
        return Response.json({
          access_token: freshJwt,
          refresh_token: "ref_rotated_2",
          expires_in: 3600,
        });
      }
      if (url.endsWith("/v1/iam/oauth/revoke")) {
        return new Response("", { status: 200 });
      }
      return new Response("[]", { status: 200 });
    }) as typeof fetch;

    const controller = new HanzoWebAuthController();
    controller.resetForTesting(
      upsertHanzoIamVaultAccount(
        EMPTY_HANZO_IAM_VAULT,
        sampleAccount({
          issuer: "https://web-auth.example",
          clientId: "hanzo-app",
          refreshToken: "ref_initial_1",
          expiresAt: 1_000,
        }),
        true,
      ),
    );

    const [t1, t2] = await Promise.all([controller.getToken(), controller.getToken()]);
    expect(t1).toBe(freshJwt);
    expect(t2).toBe(freshJwt);
    const tokenCalls = calls.filter((c) => c.url.endsWith("/v1/iam/oauth/token"));
    expect(tokenCalls).toHaveLength(1);
    expect(controller.activeAccount?.refreshToken).toBe("ref_rotated_2");

    await controller.signOut();
    const revokeCalls = calls.filter((c) => c.url.endsWith("/v1/iam/oauth/revoke"));
    expect(revokeCalls).toHaveLength(1);
    expect(new URLSearchParams(revokeCalls[0]?.body ?? "").get("token")).toBe("ref_rotated_2");
    expect(controller.activeAccount).toBeNull();
    expect(window.localStorage.getItem(HANZO_IAM_VAULT_STORAGE_KEY)).toBeNull();

    // Spent refresh token (400 invalid_grant) wipes the dead session and returns null.
    refreshMode = "spent";
    controller.resetForTesting(
      upsertHanzoIamVaultAccount(
        EMPTY_HANZO_IAM_VAULT,
        sampleAccount({
          issuer: "https://web-auth.example",
          clientId: "hanzo-app",
          refreshToken: "ref_dead",
          expiresAt: 1_000,
        }),
        true,
      ),
    );
    expect(await controller.getToken()).toBeNull();
    expect(controller.activeAccount).toBeNull();
  });

  it("goes signed out on the next read after the machine signs the identity out, without a reload", async () => {
    const shared = sampleAccount({ id: "hanzo/z", accessToken: "tok_machine" });
    let machine: { activeAccountId: string | null; accounts: unknown[] } = {
      activeAccountId: "hanzo/z",
      accounts: [shared],
    };
    globalThis.fetch = (async (input: RequestInfo | URL) =>
      String(input).endsWith("/v1/hanzo/identities")
        ? new Response(JSON.stringify(machine), { status: 200 })
        : new Response("[]", { status: 200 })) as typeof fetch;

    const controller = new HanzoWebAuthController();
    controller.resetForTesting();
    await controller.syncLocalCliIdentities();
    expect(await controller.getToken()).toBe("tok_machine");

    // `hanzo auth logout` in a terminal: the vault no longer holds it.
    machine = { activeAccountId: null, accounts: [] };
    expect(await controller.getToken()).toBeNull();
    expect(controller.activeAccount).toBeNull();
    expect(controller.accounts).toEqual([]);

    // And a sign-in in a terminal shows on the next read as well.
    machine = { activeAccountId: "hanzo/z", accounts: [shared] };
    expect(await controller.getToken()).toBe("tok_machine");
  });

  it("takes one machine read for readers that arrive together", async () => {
    let reads = 0;
    globalThis.fetch = (async (input: RequestInfo | URL) => {
      if (String(input).endsWith("/v1/hanzo/identities")) reads += 1;
      return new Response(
        JSON.stringify({ activeAccountId: "hanzo/z", accounts: [sampleAccount()] }),
        { status: 200 },
      );
    }) as typeof fetch;
    const controller = new HanzoWebAuthController();
    controller.resetForTesting();
    await controller.syncLocalCliIdentities();
    reads = 0;
    await Promise.all([controller.getToken(), controller.getToken(), controller.getToken()]);
    expect(reads).toBe(1);
  });

  it("signs in through the machine's CLI only, never beside it with its own token", async () => {
    const posts: string[] = [];
    globalThis.fetch = (async (input: RequestInfo | URL, init?: RequestInit) => {
      const url = String(input);
      if (init?.method === "POST") {
        posts.push(new URL(url).pathname);
        return new Response("no hanzo CLI on this machine", { status: 502 });
      }
      return new Response(JSON.stringify({ activeAccountId: null, accounts: [] }), { status: 200 });
    }) as typeof fetch;
    const controller = new HanzoWebAuthController();
    controller.resetForTesting();
    await controller.syncLocalCliIdentities();
    await controller.startOAuthSignIn({ brandId: "hanzo" });
    expect(posts).toEqual(["/v1/hanzo/identities/login"]);
    expect(window.location.assign).not.toHaveBeenCalled();
    expect(controller.activeAccount).toBeNull();
  });

  it("signs the machine's identity out through the CLI, which revokes it, and calls no IAM endpoint itself", async () => {
    const calls: string[] = [];
    let machine: { activeAccountId: string | null; accounts: unknown[] } = {
      activeAccountId: "hanzo/z",
      accounts: [sampleAccount({ id: "hanzo/z", accessToken: "tok_machine" })],
    };
    globalThis.fetch = (async (input: RequestInfo | URL, init?: RequestInit) => {
      const url = new URL(String(input));
      calls.push(`${init?.method ?? "GET"} ${url.pathname}`);
      if (init?.method === "POST" && url.pathname === "/v1/hanzo/identities/logout") {
        machine = { activeAccountId: null, accounts: [] };
      }
      return url.pathname.startsWith("/v1/hanzo/identities")
        ? new Response(JSON.stringify(machine), { status: 200 })
        : new Response("[]", { status: 200 });
    }) as typeof fetch;
    const controller = new HanzoWebAuthController();
    controller.resetForTesting();
    await controller.syncLocalCliIdentities();
    await controller.signOut();
    expect(controller.activeAccount).toBeNull();
    expect(calls).toContain("POST /v1/hanzo/identities/logout");
    expect(calls.filter((call) => /oauth|revoke/u.test(call))).toEqual([]);
  });
});
