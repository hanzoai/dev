// @effect-diagnostics nodeBuiltinImport:off globalDate:off globalTimers:off
import * as NodeChildProcess from "node:child_process";
import * as NodeFSP from "node:fs/promises";
import * as NodePath from "node:path";

import {
  buildHanzoIamAccountFromTokens,
  DEFAULT_HANZO_IAM_ISSUER,
  type HanzoIamAccount,
} from "@hanzo/dev-shared/hanzoIamAuth";
import {
  EMPTY_SHARED_IDENTITY,
  isSharedTokenUsable,
  parseSharedIdentity,
  sharedIdentityConfigDirectory,
  sharedIdentityDirectory,
  type SharedIdentitySnapshot,
} from "@hanzo/dev-shared/hanzoSharedIdentity";

import {
  readHanzodIdentity,
  readHanzodIdentityToken,
  readHanzodSigninOrigin,
} from "./hanzodZapClient.ts";

export interface SharedIdentityHost {
  readonly platform: string;
  readonly home: string;
  readonly env: Readonly<Record<string, string | undefined>>;
}

const read = (file: string) => NodeFSP.readFile(file, "utf8").catch(() => undefined);

/**
 * The machine's live identities: prefers hanzod's ZAP identity socket when present, falling back to
 * reading the vault files read-only. Uses `signin_origin` from `hanzod.json` when configured.
 */
export async function readSharedIdentity(
  host: SharedIdentityHost,
): Promise<SharedIdentitySnapshot> {
  const [credentials, config, zapIdentity, zapToken, signinOrigin] = await Promise.all([
    read(NodePath.join(sharedIdentityDirectory(host), "credentials")),
    read(NodePath.join(sharedIdentityConfigDirectory(host), "config.toml")),
    readHanzodIdentity(host),
    readHanzodIdentityToken(host),
    readHanzodSigninOrigin(host),
  ]);
  const vaultSnapshot = credentials
    ? parseSharedIdentity({ credentials, config, now: Date.now() })
    : EMPTY_SHARED_IDENTITY;
  if (zapIdentity.kind !== "ok") return vaultSnapshot;

  const issuer = signinOrigin ?? DEFAULT_HANZO_IAM_ISSUER;
  const existing = vaultSnapshot.accounts.find((account) => account.id === zapIdentity.id);
  const activeAccount =
    zapToken.kind === "ok"
      ? {
          ...buildHanzoIamAccountFromTokens({
            issuer,
            clientId: "hanzo-app",
            accessToken: zapToken.accessToken,
            refreshToken: existing?.refreshToken ?? null,
            idToken: null,
            userinfo: {
              sub: zapIdentity.name,
              owner: zapIdentity.owner,
              name: zapIdentity.name,
              ...(zapIdentity.email ? { email: zapIdentity.email } : {}),
            },
          }),
          id: zapIdentity.id,
          ...(zapToken.expiresAtMs === undefined ? {} : { expiresAt: zapToken.expiresAtMs }),
        }
      : existing;

  const accounts = activeAccount
    ? [...vaultSnapshot.accounts.filter((account) => account.id !== zapIdentity.id), activeAccount]
    : vaultSnapshot.accounts;
  return {
    activeAccountId: accounts.some((account) => account.id === zapIdentity.id)
      ? zapIdentity.id
      : vaultSnapshot.activeAccountId,
    accounts,
  };
}

const hanzoBinary = async (host: SharedIdentityHost): Promise<string> => {
  for (const candidate of [
    NodePath.join(host.home, ".local", "bin", "hanzo"),
    NodePath.join(host.home, ".hanzo", "bin", "hanzo"),
    "/opt/homebrew/bin/hanzo",
    "/usr/local/bin/hanzo",
  ]) {
    if (
      await NodeFSP.access(candidate).then(
        () => true,
        () => false,
      )
    )
      return candidate;
  }
  return "hanzo";
};

/**
 * Runs `hanzo auth <args>`. The CLI is the writer: it takes the vault's lock, refreshes under the
 * refresh lock, and moves the active identity. Dev never writes the vault or spends a refresh token.
 */
export async function runHanzoAuth(
  host: SharedIdentityHost,
  args: ReadonlyArray<string>,
  timeoutMs: number,
): Promise<string> {
  const binary = await hanzoBinary(host);
  return new Promise((resolve, reject) => {
    NodeChildProcess.execFile(
      binary,
      ["auth", ...args],
      { timeout: timeoutMs, windowsHide: true, env: { ...host.env, NO_COLOR: "1" } },
      (error, stdout, stderr) =>
        error ? reject(new Error(stderr.trim() || error.message)) : resolve(stdout.trim()),
    );
  });
}

/** `owner/name` of an identity as the CLI addresses it; anything else is refused before it reaches argv. */
export const IDENTITY_ID = /^[A-Za-z0-9._-]+\/[A-Za-z0-9._-]+$/u;

const renewing = new Map<string, Promise<string | undefined>>();

/**
 * Asks the CLI for a fresh token (`hanzo auth token [--as id]`), one call at a time per identity in
 * this process: every caller that arrives while one runs takes its answer. The CLI's refresh lock
 * orders the other processes. Undefined when the CLI cannot renew it.
 */
const renewToken = (host: SharedIdentityHost, id: string | null): Promise<string | undefined> => {
  const key = `${host.home}\0${id ?? ""}`;
  let run = renewing.get(key);
  if (!run) {
    run = runHanzoAuth(host, id === null ? ["token"] : ["token", "--as", id], 20_000)
      .then(
        (token) => token || undefined,
        () => undefined,
      )
      .finally(() => renewing.delete(key));
    renewing.set(key, run);
  }
  return run;
};

/** The identity hanzod's socket says is active, as the CLI addresses it; none when it names none. */
const hanzodActiveId = async (host: SharedIdentityHost): Promise<string | null> => {
  const identity = await readHanzodIdentity(host);
  return identity.kind === "ok" && IDENTITY_ID.test(identity.id) ? identity.id : null;
};

/**
 * The active identity's access token: prefers hanzod's ZAP socket (`GET /v1/identity/token`;
 * `401 spent` runs `hanzo auth token` to refresh), falling back to the vault file + CLI refresh
 * when hanzod is not running.
 */
export async function hanzoAccessToken(host: SharedIdentityHost): Promise<string | undefined> {
  const zapToken = await readHanzodIdentityToken(host);
  if (zapToken.kind === "ok") return zapToken.accessToken;
  if (zapToken.kind === "signed_out") return undefined;
  if (zapToken.kind === "spent") return renewToken(host, await hanzodActiveId(host));

  const snapshot = await readSharedIdentity(host);
  const active = snapshot.accounts.find((account) => account.id === snapshot.activeAccountId);
  return active ? identityAccessToken(host, active) : undefined;
}

/** An identity's token while the vault's is usable, else what the CLI renews it to; undefined when it cannot. */
const identityAccessToken = async (
  host: SharedIdentityHost,
  account: HanzoIamAccount,
): Promise<string | undefined> => {
  if (isSharedTokenUsable(account, Date.now())) return account.accessToken;
  return renewToken(host, account.id);
};

/** Every live identity of this machine with a token to send for it; `token` is undefined when the CLI could not renew it. */
export async function hanzoIdentityTokens(host: SharedIdentityHost): Promise<
  ReadonlyArray<{
    readonly id: string;
    readonly active: boolean;
    readonly email: string | null;
    readonly token: string | undefined;
  }>
> {
  const snapshot = await readSharedIdentity(host);
  return Promise.all(
    snapshot.accounts.map(async (account) => {
      const active = account.id === snapshot.activeAccountId;
      return {
        id: account.id,
        active,
        email: account.email,
        token: active ? await hanzoAccessToken(host) : await identityAccessToken(host, account),
      };
    }),
  );
}

/** The longest a client waits for the CLI to refresh the active identity before it is shown as is. */
const IDENTITY_REFRESH_WAIT_MS = 3_000;

/** Refresh tokens are single-use and the CLI's; a client gets access tokens only. */
const withoutRefreshTokens = (snapshot: SharedIdentitySnapshot): SharedIdentitySnapshot => ({
  ...snapshot,
  accounts: snapshot.accounts.map((account) => ({ ...account, refreshToken: null })),
});

/** The CLI may stop on a keychain approval; the account must still show from the vault file. */
const renewWithin = async (renewal: Promise<unknown>): Promise<void> => {
  let timer: ReturnType<typeof setTimeout> | undefined;
  await Promise.race([
    renewal,
    new Promise((resolve) => {
      timer = setTimeout(resolve, IDENTITY_REFRESH_WAIT_MS);
    }),
  ]);
  clearTimeout(timer);
};

/** The snapshot clients receive: prefers hanzod's socket and refreshes through the CLI when spent/expired. */
export async function readFreshSharedIdentity(
  host: SharedIdentityHost,
): Promise<SharedIdentitySnapshot> {
  const zapToken = await readHanzodIdentityToken(host);
  if (zapToken.kind === "ok") {
    return withoutRefreshTokens(await readSharedIdentity(host));
  }
  if (zapToken.kind === "spent") {
    await renewWithin(renewToken(host, await hanzodActiveId(host)));
    return withoutRefreshTokens(await readSharedIdentity(host));
  }

  const snapshot = await readSharedIdentity(host);
  const active = snapshot.accounts.find((account) => account.id === snapshot.activeAccountId);
  if (!active || isSharedTokenUsable(active, Date.now())) return withoutRefreshTokens(snapshot);
  await renewWithin(renewToken(host, active.id));
  return withoutRefreshTokens(await readSharedIdentity(host));
}
