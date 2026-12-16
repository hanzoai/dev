// @effect-diagnostics nodeBuiltinImport:off globalDate:off globalTimers:off
import * as NodeChildProcess from "node:child_process";
import * as NodeFSP from "node:fs/promises";
import * as NodePath from "node:path";

import { SIGNED_OUT } from "@hanzo/dev-usage/account";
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

/** What asking the CLI for a token came to: the token, or that the identity's session is over. */
interface Renewal {
  readonly token: string | undefined;
  readonly ended: boolean;
}

const NO_TOKEN: Renewal = { token: undefined, ended: false };

/** The CLI says an ended session on a line of its own, `signed out — sign in (owner/name): ...`, never IAM's own words. */
const endedBy = (message: string): boolean =>
  message.split("\n").some((line) =>
    line
      .trim()
      .replace(/^Error:\s*/u, "")
      .startsWith(SIGNED_OUT),
  );

const renewing = new Map<string, Promise<Renewal>>();

/**
 * Asks the CLI for a fresh token (`hanzo auth token [--as id]`), one call at a time per identity in
 * this process: every caller that arrives while one runs takes its answer. The CLI's refresh lock
 * orders the other processes.
 */
const renewToken = (host: SharedIdentityHost, id: string | null): Promise<Renewal> => {
  const key = `${host.home}\0${id ?? ""}`;
  let run = renewing.get(key);
  if (!run) {
    run = runHanzoAuth(host, id === null ? ["token"] : ["token", "--as", id], 20_000)
      .then(
        (token): Renewal => ({ token: token || undefined, ended: false }),
        (error: unknown): Renewal => ({
          token: undefined,
          ended: error instanceof Error && endedBy(error.message),
        }),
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

/** An identity's token while the vault's is usable, else what the CLI renews it to. */
const identityRenewal = async (
  host: SharedIdentityHost,
  account: HanzoIamAccount,
): Promise<Renewal> =>
  isSharedTokenUsable(account, Date.now())
    ? { token: account.accessToken, ended: false }
    : renewToken(host, account.id);

/**
 * The active identity's token: prefers hanzod's ZAP socket (`GET /v1/identity/token`; `401 spent`
 * runs `hanzo auth token` to refresh), falling back to the vault file + CLI refresh when hanzod is
 * not running.
 */
const activeRenewal = async (host: SharedIdentityHost): Promise<Renewal> => {
  const zapToken = await readHanzodIdentityToken(host);
  if (zapToken.kind === "ok") return { token: zapToken.accessToken, ended: false };
  if (zapToken.kind === "signed_out") return NO_TOKEN;
  if (zapToken.kind === "spent") return renewToken(host, await hanzodActiveId(host));

  const snapshot = await readSharedIdentity(host);
  const active = snapshot.accounts.find((account) => account.id === snapshot.activeAccountId);
  return active ? identityRenewal(host, active) : NO_TOKEN;
};

/** The active identity's access token; undefined when nobody is signed in or the CLI cannot renew it. */
export async function hanzoAccessToken(host: SharedIdentityHost): Promise<string | undefined> {
  return (await activeRenewal(host)).token;
}

/**
 * Every live identity of this machine with a token to send for it. An identity whose session the CLI
 * says is over is not listed; `token` is undefined when the CLI could not renew it for another reason.
 */
export async function hanzoIdentityTokens(host: SharedIdentityHost): Promise<
  ReadonlyArray<{
    readonly id: string;
    readonly active: boolean;
    readonly email: string | null;
    readonly token: string | undefined;
  }>
> {
  const snapshot = await readSharedIdentity(host);
  const rows = await Promise.all(
    snapshot.accounts.map(async (account) => {
      const active = account.id === snapshot.activeAccountId;
      const { token, ended } = active
        ? await activeRenewal(host)
        : await identityRenewal(host, account);
      return { id: account.id, active, email: account.email, token, ended };
    }),
  );
  return rows.flatMap(({ ended, ...row }) => (ended ? [] : [row]));
}

/** The longest a client waits for the CLI to refresh an identity before it is shown as is. */
const IDENTITY_REFRESH_WAIT_MS = 3_000;

/** Refresh tokens are single-use and the CLI's; a client gets access tokens only. */
const withoutRefreshTokens = (snapshot: SharedIdentitySnapshot): SharedIdentitySnapshot => ({
  ...snapshot,
  accounts: snapshot.accounts.map((account) => ({ ...account, refreshToken: null })),
});

/** The CLI may stop on a keychain approval; the account must still show from the vault file. */
const renewWithin = async (renewal: Promise<Renewal>): Promise<Renewal> => {
  let timer: ReturnType<typeof setTimeout> | undefined;
  const answer = await Promise.race([
    renewal,
    new Promise<Renewal>((resolve) => {
      timer = setTimeout(() => resolve(NO_TOKEN), IDENTITY_REFRESH_WAIT_MS);
    }),
  ]);
  clearTimeout(timer);
  return answer;
};

/**
 * The snapshot clients receive: prefers hanzod's socket and renews through the CLI what is spent or
 * expired. An identity the CLI says is signed out is not in it, and the active identity never falls
 * to another.
 */
export async function readFreshSharedIdentity(
  host: SharedIdentityHost,
): Promise<SharedIdentitySnapshot> {
  const zapToken = await readHanzodIdentityToken(host);
  let snapshot = await readSharedIdentity(host);
  const ended = new Set<string>();
  const renew = async (ids: ReadonlyArray<string | null>) => {
    const answers = await Promise.all(ids.map((id) => renewWithin(renewToken(host, id))));
    ids.forEach((id, index) => {
      const owner = id ?? snapshot.activeAccountId;
      if (answers[index]?.ended && owner !== null) ended.add(owner);
    });
    snapshot = await readSharedIdentity(host);
  };
  if (zapToken.kind === "spent") await renew([await hanzodActiveId(host)]);
  const stale = snapshot.accounts.filter(
    (account) => !ended.has(account.id) && !isSharedTokenUsable(account, Date.now()),
  );
  if (stale.length > 0) await renew(stale.map((account) => account.id));
  const accounts = snapshot.accounts.filter((account) => !ended.has(account.id));
  const stillActive = accounts.some((account) => account.id === snapshot.activeAccountId);
  return withoutRefreshTokens({
    activeAccountId: stillActive ? snapshot.activeAccountId : null,
    accounts,
  });
}
