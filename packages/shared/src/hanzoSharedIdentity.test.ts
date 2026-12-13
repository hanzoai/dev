import { describe, expect, it } from "vite-plus/test";

import {
  isSharedIdentityLive,
  isSharedSuperAdmin,
  isSharedTokenUsable,
  parseActiveIdentity,
  parseSharedIdentity,
  sharedIdentityConfigDirectory,
  sharedIdentityDirectory,
} from "./hanzoSharedIdentity.ts";

const b64 = (value: unknown) => Buffer.from(JSON.stringify(value)).toString("base64url");
const jwt = (claims: Record<string, unknown>) => `${b64({ alg: "none" })}.${b64(claims)}.sig`;
const entry = (claims: Record<string, unknown>, refresh = "refresh") =>
  JSON.stringify({ access_token: jwt(claims), token_type: "Bearer", refresh_token: refresh });

const CONFIG = `[auth]
provider = "hanzo"

[auth.active]
hanzo = "admin/z"

[auth.active_in.hanzo]
admin = "z"
`;

describe("shared Hanzo identity vault", () => {
  const NOW = Date.UTC(2026, 10, 21);
  const credentials = JSON.stringify({
    "hanzo/admin/z": entry({
      owner: "admin",
      name: "z",
      email: "z@hanzo.ai",
      exp: NOW / 1000 + 600,
    }),
    // Expired, but the CLI can still renew it: signed in.
    "hanzo/hanzo/z": entry({
      owner: "hanzo",
      name: "z",
      email: "z@hanzo.ai",
      exp: NOW / 1000 - 60,
    }),
    // Expired and nothing to renew it with: signed out.
    "hanzo/hanzo/a": entry({ owner: "hanzo", name: "a", exp: NOW / 1000 - 60 }, ""),
    "lux/lux/z": entry({ owner: "lux", name: "z" }),
  });
  const read = (config: string | undefined, now = NOW) =>
    parseSharedIdentity({ credentials, config, now });

  it("lists the live hanzo identities and the CLI's active one, and not a signed-out one", () => {
    const snapshot = read(CONFIG);
    expect(snapshot.activeAccountId).toBe("admin/z");
    expect(snapshot.accounts.map((a) => a.id)).toEqual(["admin/z", "hanzo/z"]);
    expect(snapshot.accounts[0]?.email).toBe("z@hanzo.ai");
    expect(isSharedSuperAdmin(snapshot.accounts[0]!)).toBe(true);
    expect(isSharedSuperAdmin(snapshot.accounts[1]!)).toBe(false);
  });

  it("is signed out, not another identity, when the active one is not live", () => {
    const snapshot = read('[auth.active]\nhanzo = "hanzo/a"\n');
    expect(snapshot.activeAccountId).toBeNull();
    expect(snapshot.accounts.map((a) => a.id)).toEqual(["admin/z", "hanzo/z"]);
    expect(read('[auth.active]\nhanzo = "hanzo/nobody"\n').activeAccountId).toBeNull();
  });

  it("takes the first live identity only when the index names none", () => {
    expect(read(undefined).activeAccountId).toBe("admin/z");
    expect(parseActiveIdentity('[auth.active]\nhanzo = "hanzo/z"\n')).toBe("hanzo/z");
  });

  it("is signed out when every identity is dead", () => {
    const dead = JSON.stringify({
      "hanzo/hanzo/a": entry({ owner: "hanzo", name: "a", exp: NOW / 1000 - 60 }, ""),
      "hanzo/hanzo/b": entry({ owner: "hanzo", name: "b", exp: NOW / 1000 - 60 }, ""),
    });
    expect(parseSharedIdentity({ credentials: dead, config: CONFIG, now: NOW })).toEqual({
      activeAccountId: null,
      accounts: [],
    });
  });

  it("calls an identity live when its token is usable or can be renewed, one predicate for both", () => {
    const [live, renewable] = read(CONFIG).accounts;
    expect(isSharedTokenUsable(live, NOW)).toBe(true);
    expect(isSharedTokenUsable(renewable, NOW)).toBe(false);
    expect(isSharedIdentityLive(renewable, NOW)).toBe(true);
    expect(
      isSharedIdentityLive({ accessToken: "t", expiresAt: NOW - 1, refreshToken: null }, NOW),
    ).toBe(false);
    expect(isSharedTokenUsable(live, NOW + 590_000)).toBe(false);
  });

  it("is empty for a missing or corrupt vault", () => {
    expect(
      parseSharedIdentity({ credentials: undefined, config: CONFIG, now: NOW }).accounts,
    ).toEqual([]);
    expect(
      parseSharedIdentity({ credentials: "{nope", config: CONFIG, now: NOW }).accounts,
    ).toEqual([]);
  });

  it("places the vault in the local data directory and the index in the config directory", () => {
    const env = {};
    expect(sharedIdentityDirectory({ platform: "darwin", home: "/h", env })).toBe(
      "/h/Library/Application Support/hanzo",
    );
    expect(sharedIdentityDirectory({ platform: "linux", home: "/h", env })).toBe(
      "/h/.local/share/hanzo",
    );
    expect(sharedIdentityConfigDirectory({ platform: "darwin", home: "/h", env })).toBe(
      "/h/Library/Application Support/hanzo",
    );
    expect(sharedIdentityConfigDirectory({ platform: "linux", home: "/h", env })).toBe(
      "/h/.config/hanzo",
    );
    expect(
      sharedIdentityConfigDirectory({
        platform: "linux",
        home: "/h",
        env: { XDG_CONFIG_HOME: "/x" },
      }),
    ).toBe("/x/hanzo");
    expect(
      sharedIdentityConfigDirectory({
        platform: "win32",
        home: "C:\\h",
        env: { APPDATA: "C:\\R" },
      }),
    ).toBe("C:\\R\\hanzo");
  });
});
