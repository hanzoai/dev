import { describe, expect, it, vi } from "vite-plus/test";
import {
  buildHanzoApiHeaders,
  buildHanzoIamAccountFromTokens,
  buildHanzoIamAuthorizeUrl,
  buildHanzoSurfaceLaunchUrl,
  createPkceChallengeS256,
  createPkceVerifier,
  decodeHanzoJwtClaims,
  fetchHanzoBillingSummary,
  getHanzoIamBrand,
  HANZO_SUBSCRIPTION_PLANS,
  parseHanzoIamCallbackUrl,
  refreshHanzoIamAccount,
  removeHanzoIamVaultAccount,
  resolveActiveHanzoOrgId,
  resolveIamRevocationEndpoint,
  revokeHanzoIamAccount,
  switchHanzoIamVaultOrg,
  upsertHanzoIamVaultAccount,
  IAM_DISCOVERY_TTL_MS,
  resolveIamEndpoints,
} from "./hanzoIamAuth.ts";

function makeJwt(payload: Record<string, unknown>): string {
  const encode = (obj: unknown) => Buffer.from(JSON.stringify(obj), "utf8").toString("base64url");
  return `${encode({ alg: "RS256", typ: "JWT" })}.${encode(payload)}.sig`;
}

describe("resolveIamEndpoints cache", () => {
  const doc = (issuer: string) =>
    Response.json({
      issuer,
      jwks_uri: `${issuer}/jwks`,
      token_endpoint: `${issuer}/t`,
      userinfo_endpoint: `${issuer}/u`,
    });

  it("follows a moved issuer after the TTL and keeps the last good document when a refresh fails", async () => {
    vi.useFakeTimers();
    try {
      let current: () => Response = () => doc("https://old.example");
      const fetchImpl = vi.fn(async () => current()) as unknown as typeof globalThis.fetch;
      const origin = "https://ttl.example";

      expect((await resolveIamEndpoints(origin, fetchImpl)).issuer).toBe("https://old.example");
      current = () => doc("https://new.example");
      // Within the TTL the cached document is served without a fetch.
      await vi.advanceTimersByTimeAsync(IAM_DISCOVERY_TTL_MS - 1000);
      expect((await resolveIamEndpoints(origin, fetchImpl)).issuer).toBe("https://old.example");
      expect(fetchImpl).toHaveBeenCalledTimes(1);
      // Past the TTL discovery is read again and the move is picked up.
      await vi.advanceTimersByTimeAsync(2000);
      expect((await resolveIamEndpoints(origin, fetchImpl)).issuer).toBe("https://new.example");
      expect(fetchImpl).toHaveBeenCalledTimes(2);

      // A failing refresh keeps the last good document, and the next attempt can recover.
      current = () => new Response("down", { status: 503 });
      await vi.advanceTimersByTimeAsync(IAM_DISCOVERY_TTL_MS + 1000);
      expect((await resolveIamEndpoints(origin, fetchImpl)).issuer).toBe("https://new.example");
      current = () => doc("https://newer.example");
      await vi.advanceTimersByTimeAsync(31_000);
      expect((await resolveIamEndpoints(origin, fetchImpl)).issuer).toBe("https://newer.example");
    } finally {
      vi.useRealTimers();
    }
  });

  it("does not remember a host that has never served discovery", async () => {
    const fetchImpl = vi.fn(
      async () => new Response("no", { status: 404 }),
    ) as unknown as typeof globalThis.fetch;
    const origin = "https://none.example";
    expect((await resolveIamEndpoints(origin, fetchImpl)).issuer).toBeNull();
    expect((await resolveIamEndpoints(origin, fetchImpl)).jwks).toBeNull();
    expect(fetchImpl).toHaveBeenCalledTimes(2);
  });
});

describe("hanzoIamAuth", () => {
  it("reads token and userinfo endpoints from OIDC discovery", async () => {
    const fetchImpl = (async (url: string) => {
      expect(url).toBe("https://disco.example/.well-known/openid-configuration");
      return Response.json({
        issuer: "https://iam.example",
        authorization_endpoint: "https://iam.example/v1/iam/oauth/authorize",
        jwks_uri: "https://iam.example/v1/iam/.well-known/jwks",
        token_endpoint: "https://iam.example/v1/iam/oauth/token",
        userinfo_endpoint: "https://iam.example/v1/iam/oauth/userinfo",
      });
    }) as unknown as typeof fetch;
    expect(await resolveIamEndpoints("https://disco.example", fetchImpl)).toEqual({
      issuer: "https://iam.example",
      authorize: "https://iam.example/v1/iam/oauth/authorize",
      jwks: "https://iam.example/v1/iam/.well-known/jwks",
      token: "https://iam.example/v1/iam/oauth/token",
      userinfo: "https://iam.example/v1/iam/oauth/userinfo",
    });
  });

  it("resolves all four Hanzo ecosystem IAM brands and defaults to hanzo.ai", () => {
    expect(getHanzoIamBrand("hanzo")).toEqual({
      id: "hanzo",
      label: "Hanzo",
      issuer: "https://hanzo.ai",
      clientId: "hanzo-app",
      defaultClientId: "hanzo-app",
    });
    expect(getHanzoIamBrand("lux").issuer).toBe("https://lux.id");
    expect(getHanzoIamBrand("zoo").issuer).toBe("https://zoolabs.id");
    expect(getHanzoIamBrand("pars").issuer).toBe("https://pars.id");
    expect(getHanzoIamBrand("unknown").issuer).toBe("https://hanzo.ai");
  });

  it("builds standard OIDC PKCE S256 authorize URLs", () => {
    const verifier = createPkceVerifier(new Uint8Array(32).fill(7));
    const challenge = createPkceChallengeS256(verifier);
    const url = new URL(
      buildHanzoIamAuthorizeUrl({
        issuer: "https://hanzo.ai",
        clientId: "hanzo-app",
        redirectUri: "hanzodev://oauth/callback",
        state: "state-123",
        codeChallenge: challenge,
      }),
    );
    expect(url.origin).toBe("https://hanzo.ai");
    expect(url.pathname).toBe("/login");
    expect(url.searchParams.get("client_id")).toBe("hanzo-app");
    expect(url.searchParams.get("redirect_uri")).toBe("hanzodev://oauth/callback");
    expect(url.searchParams.get("code_challenge")).toBe(challenge);
    expect(url.searchParams.get("code_challenge_method")).toBe("S256");
    expect(url.searchParams.get("scope")).toBe("openid profile email offline_access");
  });

  it("parses hanzo:// and hanzodev:// OAuth deep-link callbacks and ignores unrelated links", () => {
    expect(
      parseHanzoIamCallbackUrl("hanzo://oauth/callback?code=abc123&state=xyz789&brand=hanzo"),
    ).toEqual({
      code: "abc123",
      state: "xyz789",
      error: null,
      errorDescription: null,
      brand: "hanzo",
    });
    expect(parseHanzoIamCallbackUrl("hanzodev://oauth/lux?code=lux_code&state=s2")).toEqual({
      code: "lux_code",
      state: "s2",
      error: null,
      errorDescription: null,
      brand: "lux",
    });
    expect(
      parseHanzoIamCallbackUrl(
        "hanzo-dev://--/oauth/callback?error=access_denied&error_description=User+cancelled",
      ),
    ).toEqual({
      code: null,
      state: null,
      error: "access_denied",
      errorDescription: "User cancelled",
      brand: null,
    });
    expect(parseHanzoIamCallbackUrl("hanzodev://pair?url=https%3A%2F%2Fexample.com")).toBeNull();
    expect(parseHanzoIamCallbackUrl("hanzodev://new?prompt=hello")).toBeNull();
  });

  it("decodes JWT claims, persists X-Org-Id across accounts, and builds X-Org-Id API headers", () => {
    const tokenA = makeJwt({
      sub: "z",
      owner: "hanzo",
      name: "z",
      email: "z@hanzo.ai",
      organizations: ["hanzo", "lux", { id: "zoo-labs", displayName: "Zoo Labs" }],
      exp: 1_900_000_000,
      iss: "https://hanzo.id",
    });
    const tokenB = makeJwt({
      sub: "z",
      owner: "admin",
      name: "z",
      email: "admin@hanzo.ai",
      exp: 1_900_000_000,
      iss: "https://hanzo.id",
    });

    expect(decodeHanzoJwtClaims(tokenA)).toMatchObject({
      subject: "z",
      owner: "hanzo",
      email: "z@hanzo.ai",
      issuer: "https://hanzo.id",
    });

    const acctA = buildHanzoIamAccountFromTokens({
      issuer: "https://hanzo.id",
      clientId: "hanzo-app",
      accessToken: tokenA,
    });
    const acctB = buildHanzoIamAccountFromTokens({
      issuer: "https://hanzo.id",
      clientId: "hanzo-app",
      accessToken: tokenB,
    });
    expect(acctA.id).toBe("hanzo/z");
    expect(acctA.organizations?.map((o) => o.id)).toEqual(["hanzo", "lux", "zoo-labs"]);
    expect(acctB.id).toBe("admin/z");

    let vault = upsertHanzoIamVaultAccount({ activeAccountId: null, accounts: [] }, acctA);
    expect(resolveActiveHanzoOrgId(vault)).toBeNull();

    vault = switchHanzoIamVaultOrg(vault, "zoo-labs");
    expect(resolveActiveHanzoOrgId(vault)).toBe("zoo-labs");
    expect(
      buildHanzoApiHeaders({
        accessToken: acctA.accessToken,
        orgId: resolveActiveHanzoOrgId(vault),
      }),
    ).toEqual({
      Accept: "application/json",
      Authorization: `Bearer ${acctA.accessToken}`,
      "X-Org-Id": "zoo-labs",
    });

    vault = upsertHanzoIamVaultAccount(vault, acctB);
    expect(vault.activeAccountId).toBe("admin/z");
    expect(resolveActiveHanzoOrgId(vault)).toBeNull();

    vault = removeHanzoIamVaultAccount(vault, "admin/z");
    expect(vault.activeAccountId).toBe("hanzo/z");
    expect(resolveActiveHanzoOrgId(vault)).toBe("zoo-labs");
  });

  it("queries billing summary with X-Org-Id and exposes canonical Go/Pro/Team/Ultra plans", async () => {
    expect(HANZO_SUBSCRIPTION_PLANS.map((p) => `${p.name}:${p.priceLabel}`)).toEqual([
      "Free:$0/mo",
      "Go:$8/mo",
      "Pro:$15/mo",
      "Team:Team",
      "Ultra:$195/mo",
    ]);

    const fetchMock = vi.fn(async (_input: RequestInfo | URL, init?: RequestInit) => {
      expect((init?.headers as Record<string, string> | undefined)?.["X-Org-Id"]).toBe("hanzo");
      return new Response(
        JSON.stringify({
          plan: "ultra",
          credit_balance_cents: 14_250,
          monthly_used_cents: 4_800,
          monthly_limit_cents: 25_000,
        }),
        { status: 200, headers: { "Content-Type": "application/json" } },
      );
    });

    const summary = await fetchHanzoBillingSummary({
      accessToken: "tok_live",
      orgId: "hanzo",
      fetchImpl: fetchMock as unknown as typeof globalThis.fetch,
    });
    expect(summary).toEqual({
      planId: "ultra",
      planName: "Ultra",
      priceLabel: "$195/mo",
      creditBalanceCents: 14_250,
      monthlyUsedCents: 4_800,
      monthlyLimitCents: 25_000,
      billingPortalUrl: "https://billing.hanzo.ai/?org=hanzo",
    });

    expect(
      buildHanzoSurfaceLaunchUrl("https://platform.hanzo.ai", {
        orgId: "hanzo",
        accountId: "hanzo/z",
      }),
    ).toBe("https://platform.hanzo.ai/?org=hanzo&account=hanzo%2Fz");
  });

  it("rotates refresh tokens and flags spent credentials on 400/401/403", async () => {
    const rotatedJwt = makeJwt({ owner: "hanzo", name: "z", sub: "z", exp: 2_000_000_000 });
    const fetchOk = vi.fn(async (input: RequestInfo | URL, init?: RequestInit) => {
      const url = String(input);
      if (url.endsWith("/.well-known/openid-configuration")) {
        return Response.json({
          issuer: "https://rotate.example",
          token_endpoint: "https://rotate.example/v1/iam/oauth/token",
          userinfo_endpoint: "https://rotate.example/v1/iam/oauth/userinfo",
          revocation_endpoint: "https://rotate.example/v1/iam/oauth/revoke",
        });
      }
      expect(url).toBe("https://rotate.example/v1/iam/oauth/token");
      const params = new URLSearchParams(String(init?.body ?? ""));
      expect(params.get("grant_type")).toBe("refresh_token");
      expect(params.get("refresh_token")).toBe("rt-1");
      expect(params.get("client_id")).toBe("hanzo-app");
      return Response.json({
        access_token: rotatedJwt,
        refresh_token: "rt-2",
        expires_in: 3600,
      });
    }) as unknown as typeof fetch;

    const acct = buildHanzoIamAccountFromTokens({
      issuer: "https://rotate.example",
      clientId: "hanzo-app",
      accessToken: makeJwt({ owner: "hanzo", name: "z", sub: "z", exp: 1_000 }),
      refreshToken: "rt-1",
    });
    const refreshed = await refreshHanzoIamAccount(acct, fetchOk);
    expect(refreshed.accessToken).toBe(rotatedJwt);
    expect(refreshed.refreshToken).toBe("rt-2");

    const fetchDenied = vi.fn(async (input: RequestInfo | URL) => {
      const url = String(input);
      if (url.endsWith("/.well-known/openid-configuration")) {
        return new Response("no", { status: 404 });
      }
      return new Response("invalid_grant", { status: 400 });
    }) as unknown as typeof fetch;
    await expect(
      refreshHanzoIamAccount({ ...acct, issuer: "https://denied.example" }, fetchDenied),
    ).rejects.toMatchObject({ name: "HanzoIamRefreshError", status: 400, isSpent: true });
  });

  it("revokes refresh tokens using discovery revocation_endpoint or HIP-0111 fallback", async () => {
    const calls: Array<{ url: string; body: string }> = [];
    const fetchMock = vi.fn(async (input: RequestInfo | URL, init?: RequestInit) => {
      const url = String(input);
      if (url.endsWith("/.well-known/openid-configuration")) {
        if (url.startsWith("https://disco-revoke.example")) {
          return Response.json({
            issuer: "https://disco-revoke.example",
            token_endpoint: "https://disco-revoke.example/v1/iam/oauth/token",
            userinfo_endpoint: "https://disco-revoke.example/v1/iam/oauth/userinfo",
            revocation_endpoint: "https://disco-revoke.example/custom/revoke",
          });
        }
        return new Response("no", { status: 404 });
      }
      calls.push({ url, body: String(init?.body ?? "") });
      return new Response("", { status: 200 });
    }) as unknown as typeof fetch;

    expect(await resolveIamRevocationEndpoint("https://disco-revoke.example", fetchMock)).toBe(
      "https://disco-revoke.example/custom/revoke",
    );
    expect(await resolveIamRevocationEndpoint("https://fallback-revoke.example", fetchMock)).toBe(
      "https://fallback-revoke.example/v1/iam/oauth/revoke",
    );

    const revoked = await revokeHanzoIamAccount(
      {
        issuer: "https://disco-revoke.example",
        clientId: "hanzo-app",
        refreshToken: "rt-revoke-1",
      },
      fetchMock,
    );
    expect(revoked).toBe(true);
    expect(calls[0]?.url).toBe("https://disco-revoke.example/custom/revoke");
    const params = new URLSearchParams(calls[0]?.body ?? "");
    expect(params.get("token")).toBe("rt-revoke-1");
    expect(params.get("token_type_hint")).toBe("refresh_token");
    expect(params.get("client_id")).toBe("hanzo-app");

    expect(
      await revokeHanzoIamAccount(
        { issuer: "https://disco-revoke.example", clientId: "hanzo-app", refreshToken: null },
        fetchMock,
      ),
    ).toBe(false);
  });
});

describe("the org stated to the API", () => {
  const accountFor = (claims: Record<string, unknown>) =>
    buildHanzoIamAccountFromTokens({
      issuer: "https://hanzo.ai",
      clientId: "hanzo-app",
      accessToken: makeJwt({ sub: "u-1", name: "ada", owner: "hanzo", ...claims }),
    });
  const vaultFor = (claims: Record<string, unknown>) =>
    upsertHanzoIamVaultAccount({ activeAccountId: null, accounts: [] }, accountFor(claims));
  const member = { orgs: [{ org: "acme", role: "owner" }, { org: "beta", role: "member" }] };

  it("is none until the person chooses one, whatever the application's org is", () => {
    const vault = vaultFor(member);
    expect(resolveActiveHanzoOrgId(vault)).toBeNull();
    // the application's org, stored by an earlier default, is not a choice
    expect(resolveActiveHanzoOrgId({ ...vault, activeOrgId: "hanzo" })).toBeNull();
  });

  it("is the chosen org while the token signs it", () => {
    const vault = vaultFor(member);
    expect(resolveActiveHanzoOrgId(switchHanzoIamVaultOrg(vault, "beta"))).toBe("beta");
    expect(resolveActiveHanzoOrgId(switchHanzoIamVaultOrg(vault, "hanzo"))).toBeNull();
  });

  it("is any chosen org for a SuperAdmin, and for a token that signs no memberships", () => {
    const root = vaultFor({ orgs: [{ org: "admin", role: "admin" }] });
    expect(resolveActiveHanzoOrgId(switchHanzoIamVaultOrg(root, "customer"))).toBe("customer");
    expect(resolveActiveHanzoOrgId(switchHanzoIamVaultOrg(vaultFor({}), "acme"))).toBe("acme");
  });
});
