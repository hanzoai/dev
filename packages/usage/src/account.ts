import type { ProviderSnapshot } from "./schema.ts";

type Who = Pick<ProviderSnapshot, "label" | "account">;

/** What an account that cannot be read for want of a sign-in says: the one sentence, whichever the provider. */
// oxlint-disable-next-line hanzo/no-em-dash-copy -- the one sentence an unsigned-in account says is specified with this dash
export const SIGNED_OUT = "signed out — sign in";

/** Whether the reading failed because the account is signed out. */
export const isSignedOut = (s: Pick<ProviderSnapshot, "error">): boolean => s.error === SIGNED_OUT;

/** "Work (z@example.com)", or whichever half the account has. Empty when it has neither. */
export const accountSuffix = ({ label, account }: Who): string =>
  [label, account ? (label ? `(${account})` : account) : undefined].filter(Boolean).join(" ");

/** "Claude · Work (z@example.com)". */
export const accountName = (s: Who, providerName: string): string => {
  const who = accountSuffix(s);
  if (!who) return providerName;
  return s.label ? `${providerName} · ${who}` : `${providerName} (${who})`;
};

/** One key per account of a provider. */
export const snapshotKey = (s: Pick<ProviderSnapshot, "provider" | "instance">): string =>
  `${s.provider}|${s.instance ?? ""}`;
