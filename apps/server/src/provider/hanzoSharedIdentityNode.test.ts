// @effect-diagnostics nodeBuiltinImport:off globalDate:off
import * as NodeFSP from "node:fs/promises";
import * as NodeOS from "node:os";
import * as NodePath from "node:path";
import { describe, expect, it } from "vite-plus/test";

import {
  hanzoAccessToken,
  hanzoIdentityTokens,
  readFreshSharedIdentity,
  readSharedIdentity,
  runHanzoAuth,
} from "./hanzoSharedIdentityNode.ts";

const b64 = (value: unknown) => Buffer.from(JSON.stringify(value)).toString("base64url");
const jwt = (claims: Record<string, unknown>) => `${b64({ alg: "none" })}.${b64(claims)}.sig`;
const tokenSet = (exp: number) =>
  JSON.stringify({
    access_token: jwt({ owner: "hanzo", name: "z", email: "z@hanzo.ai", exp }),
    refresh_token: "r",
  });

async function machine(exp: number) {
  const home = await NodeFSP.mkdtemp(NodePath.join(NodeOS.tmpdir(), "hanzo-identity-"));
  const dir = NodePath.join(home, ".local", "share", "hanzo");
  const bin = NodePath.join(home, ".local", "bin");
  await NodeFSP.mkdir(dir, { recursive: true });
  await NodeFSP.mkdir(bin, { recursive: true });
  await NodeFSP.writeFile(
    NodePath.join(dir, "credentials"),
    JSON.stringify({ "hanzo/hanzo/z": tokenSet(exp) }),
  );
  const config = NodePath.join(home, ".config", "hanzo");
  await NodeFSP.mkdir(config, { recursive: true });
  await NodeFSP.writeFile(
    NodePath.join(config, "config.toml"),
    '[auth.active]\nhanzo = "hanzo/z"\n',
  );
  return { home, dir, bin, host: { platform: "linux", home, env: {} } };
}

// oxlint-disable-next-line hanzo/no-wall-clock-in-tests -- readSharedIdentity judges expiry against the real clock, so fixtures must be relative to it.
const FRESH_EXP = Math.floor(Date.now() / 1000) + 3600;

describe("machine Hanzo identity", () => {
  it("serves an unexpired token from the vault without running the CLI", async () => {
    const m = await machine(FRESH_EXP);
    const snapshot = await readSharedIdentity(m.host);
    expect(snapshot.accounts[0]?.email).toBe("z@hanzo.ai");
    expect(await hanzoAccessToken(m.host)).toBe(snapshot.accounts[0]?.accessToken);
  });

  it("asks the CLI to refresh an expired token and never touches the vault itself", async () => {
    // oxlint-disable-next-line hanzo/no-wall-clock-in-tests -- readSharedIdentity judges expiry against the real clock, so fixtures must be relative to it.
    const m = await machine(Math.floor(Date.now() / 1000) - 600);
    const before = await NodeFSP.readFile(NodePath.join(m.dir, "credentials"), "utf8");
    const fresh = tokenSet(FRESH_EXP);
    // The stand-in CLI behaves as the real one: it rewrites the vault under its own lock.
    await NodeFSP.writeFile(
      NodePath.join(m.bin, "hanzo"),
      `#!/bin/sh\nprintf '%s' '${JSON.stringify({ "hanzo/hanzo/z": fresh }).replace(/'/gu, "")}' > '${NodePath.join(m.dir, "credentials")}'\nprintf 'fresh-token'\n`,
      { mode: 0o755 },
    );
    expect(await NodeFSP.readFile(NodePath.join(m.dir, "credentials"), "utf8")).toBe(before);
    expect(await hanzoAccessToken(m.host)).toBe("fresh-token");
    const snapshot = await readFreshSharedIdentity(m.host);
    // oxlint-disable-next-line hanzo/no-wall-clock-in-tests -- readSharedIdentity judges expiry against the real clock, so fixtures must be relative to it.
    expect(snapshot.accounts[0]?.expiresAt).toBeGreaterThan(Date.now());
    expect(snapshot.accounts[0]?.refreshToken).toBeNull();
  });

  it("returns no token when refresh fails, which is when sign-in is asked for", async () => {
    // oxlint-disable-next-line hanzo/no-wall-clock-in-tests -- readSharedIdentity judges expiry against the real clock, so fixtures must be relative to it.
    const m = await machine(Math.floor(Date.now() / 1000) - 600);
    await NodeFSP.writeFile(NodePath.join(m.bin, "hanzo"), "#!/bin/sh\necho denied >&2\nexit 1\n", {
      mode: 0o755,
    });
    expect(await hanzoAccessToken(m.host)).toBeUndefined();
  });

  it("lists only live identities, and names the CLI's active one from the CLI's own config", async () => {
    const m = await machine(FRESH_EXP);
    const other = JSON.stringify({
      access_token: jwt({ owner: "admin", name: "a", exp: FRESH_EXP }),
      refresh_token: "r",
    });
    const dead = JSON.stringify({
      // oxlint-disable-next-line hanzo/no-wall-clock-in-tests -- readSharedIdentity judges expiry against the real clock, so fixtures must be relative to it.
      access_token: jwt({ owner: "hanzo", name: "a", exp: Math.floor(Date.now() / 1000) - 600 }),
    });
    await NodeFSP.writeFile(
      NodePath.join(m.dir, "credentials"),
      JSON.stringify({
        "hanzo/hanzo/z": tokenSet(FRESH_EXP),
        "hanzo/admin/a": other,
        "hanzo/hanzo/a": dead,
      }),
    );
    const snapshot = await readFreshSharedIdentity(m.host);
    expect(snapshot.accounts.map((a) => a.id).toSorted()).toEqual(["admin/a", "hanzo/z"]);
    expect(snapshot.activeAccountId).toBe("hanzo/z");
  });

  it("hands usage a token for each live identity: the vault's while usable, the CLI's renewal when expired", async () => {
    const m = await machine(FRESH_EXP);
    const expired = JSON.stringify({
      // oxlint-disable-next-line hanzo/no-wall-clock-in-tests -- readSharedIdentity judges expiry against the real clock, so fixtures must be relative to it.
      access_token: jwt({ owner: "admin", name: "a", exp: Math.floor(Date.now() / 1000) - 600 }),
      refresh_token: "r",
    });
    await NodeFSP.writeFile(
      NodePath.join(m.dir, "credentials"),
      JSON.stringify({ "hanzo/hanzo/z": tokenSet(FRESH_EXP), "hanzo/admin/a": expired }),
    );
    await NodeFSP.writeFile(
      NodePath.join(m.bin, "hanzo"),
      `#!/bin/sh\n[ "$4" = "admin/a" ] && printf 'renewed-admin-a' && exit 0\nexit 1\n`,
      { mode: 0o755 },
    );
    const rows = await hanzoIdentityTokens(m.host);
    const byId = new Map(rows.map((row) => [row.id, row]));
    expect([...byId.keys()].toSorted()).toEqual(["admin/a", "hanzo/z"]);
    expect(byId.get("hanzo/z")?.active).toBe(true);
    const held = (await readSharedIdentity(m.host)).accounts.find((a) => a.id === "hanzo/z");
    expect(byId.get("hanzo/z")?.token).toBe(held?.accessToken);
    expect(byId.get("admin/a")?.active).toBe(false);
    expect(byId.get("admin/a")?.token).toBe("renewed-admin-a");
  });

  it("gives a live identity the CLI cannot renew no token, and an empty machine no identities", async () => {
    // oxlint-disable-next-line hanzo/no-wall-clock-in-tests -- readSharedIdentity judges expiry against the real clock, so fixtures must be relative to it.
    const m = await machine(Math.floor(Date.now() / 1000) - 600);
    await NodeFSP.writeFile(NodePath.join(m.bin, "hanzo"), "#!/bin/sh\necho denied >&2\nexit 1\n", {
      mode: 0o755,
    });
    expect(await hanzoIdentityTokens(m.host)).toEqual([
      { id: "hanzo/z", active: true, email: "z@hanzo.ai", token: undefined },
    ]);
    const empty = await NodeFSP.mkdtemp(NodePath.join(NodeOS.tmpdir(), "hanzo-identity-"));
    expect(await hanzoIdentityTokens({ platform: "linux", home: empty, env: {} })).toEqual([]);
  });

  it("runs one `hanzo auth token` for any number of concurrent reads of an expired identity", async () => {
    // oxlint-disable-next-line hanzo/no-wall-clock-in-tests -- readSharedIdentity judges expiry against the real clock, so fixtures must be relative to it.
    const m = await machine(Math.floor(Date.now() / 1000) - 600);
    const log = NodePath.join(m.home, "calls.log");
    await NodeFSP.writeFile(
      NodePath.join(m.bin, "hanzo"),
      `#!/bin/sh\necho "$@" >> '${log}'\nsleep 0.3\nprintf renewed\n`,
      { mode: 0o755 },
    );
    const reads = await Promise.all([
      ...Array.from({ length: 6 }, () => hanzoAccessToken(m.host)),
      ...Array.from({ length: 3 }, () =>
        hanzoIdentityTokens(m.host).then((rows) => rows[0]?.token),
      ),
    ]);
    expect(new Set(reads)).toEqual(new Set(["renewed"]));
    expect((await NodeFSP.readFile(log, "utf8")).trim().split("\n")).toEqual([
      "auth token --as hanzo/z",
    ]);
  });

  it("is signed out on the next read after the CLI signs the identity out, from Dev or from a terminal", async () => {
    const m = await machine(FRESH_EXP);
    const vault = NodePath.join(m.dir, "credentials");
    const log = NodePath.join(m.home, "calls.log");
    // The stand-in CLI revokes and forgets, as `hanzo auth logout` does.
    await NodeFSP.writeFile(
      NodePath.join(m.bin, "hanzo"),
      `#!/bin/sh\necho "$@" >> '${log}'\nprintf '{}' > '${vault}'\n`,
      { mode: 0o755 },
    );
    expect((await readFreshSharedIdentity(m.host)).activeAccountId).toBe("hanzo/z");
    await runHanzoAuth(m.host, ["logout", "hanzo/z"], 5_000);
    expect((await NodeFSP.readFile(log, "utf8")).trim()).toBe("auth logout hanzo/z");
    expect(await readFreshSharedIdentity(m.host)).toEqual({ activeAccountId: null, accounts: [] });
    expect(await hanzoAccessToken(m.host)).toBeUndefined();
    expect(await hanzoIdentityTokens(m.host)).toEqual([]);

    await NodeFSP.writeFile(vault, JSON.stringify({ "hanzo/hanzo/z": tokenSet(FRESH_EXP) }));
    expect((await readSharedIdentity(m.host)).activeAccountId).toBe("hanzo/z");
    // A sign-out in a terminal edits the same file; no Dev copy outlives it.
    await NodeFSP.unlink(vault);
    expect(await readSharedIdentity(m.host)).toEqual({ activeAccountId: null, accounts: [] });
    expect(await hanzoAccessToken(m.host)).toBeUndefined();
  });

  it("does not list an identity the CLI says is signed out, and never falls to another", async () => {
    const m = await machine(FRESH_EXP);
    // oxlint-disable-next-line hanzo/no-wall-clock-in-tests -- readSharedIdentity judges expiry against the real clock, so fixtures must be relative to it.
    const stale = Math.floor(Date.now() / 1000) - 600;
    await NodeFSP.writeFile(
      NodePath.join(m.dir, "credentials"),
      JSON.stringify({
        "hanzo/hanzo/z": tokenSet(stale),
        "hanzo/admin/a": JSON.stringify({
          access_token: jwt({ owner: "admin", name: "a", exp: FRESH_EXP }),
          refresh_token: "r",
        }),
      }),
    );
    // The CLI's own words for an ended session, as it prints them.
    await NodeFSP.writeFile(
      NodePath.join(m.bin, "hanzo"),
      `#!/bin/sh\necho 'stale delegate: a note before the answer' >&2\necho 'Error: signed out — sign in (hanzo/z): hanzo auth login --account hanzo/z' >&2\nexit 1\n`,
      { mode: 0o755 },
    );
    expect(await readFreshSharedIdentity(m.host)).toMatchObject({
      activeAccountId: null,
      accounts: [{ id: "admin/a" }],
    });
    expect(await hanzoAccessToken(m.host)).toBeUndefined();
    expect((await hanzoIdentityTokens(m.host)).map((row) => row.id)).toEqual(["admin/a"]);
  });

  it("keeps an identity the CLI could not renew for any other reason, with no token", async () => {
    // oxlint-disable-next-line hanzo/no-wall-clock-in-tests -- readSharedIdentity judges expiry against the real clock, so fixtures must be relative to it.
    const m = await machine(Math.floor(Date.now() / 1000) - 600);
    await NodeFSP.writeFile(
      NodePath.join(m.bin, "hanzo"),
      "#!/bin/sh\necho 'could not reach hanzo.id' >&2\nexit 1\n",
      { mode: 0o755 },
    );
    expect((await readFreshSharedIdentity(m.host)).activeAccountId).toBe("hanzo/z");
    expect(await hanzoIdentityTokens(m.host)).toEqual([
      { id: "hanzo/z", active: true, email: "z@hanzo.ai", token: undefined },
    ]);
  });
});
