import { snapshotKey } from "./account.ts";
import { AUTO_DETECT_PROVIDERS, CATALOG, DEFAULT_ENABLED, providerById } from "./catalog.ts";
import type { HanzoIdentityReading, UsageEnv } from "./env.ts";
import { NotConfigured, type Instance } from "./fetchers.ts";
import { CONNECTORS, FETCHERS } from "./readers.ts";
import { evaluate, type LimitAlert, type NotifyState } from "./notify.ts";
import type {
  CostDay,
  ProviderSnapshot,
  UsageReport,
  UsageSettings,
  UsageSummary,
} from "./schema.ts";
import { fetchStatus } from "./status.ts";

/** Shown before the user chooses: the defaults, and any provider the user configured an instance of. */
export const isEnabled = (settings: UsageSettings, id: string, configured = false): boolean =>
  settings.providers[id]?.enabled ?? (configured || DEFAULT_ENABLED.includes(id));

/**
 * What the host already knows without a network call here: the provider instances the user configured,
 * limit windows from the provider sessions it runs, and per-day cost from the transcripts it already scans.
 */
export interface HostReadings {
  readonly instances: ReadonlyArray<Instance & { readonly provider: string }>;
  readonly local: ReadonlyArray<ProviderSnapshot>;
  readonly cost: ReadonlyArray<CostDay>;
  /** Provider API keys resolved from configured instance environments and secrets. */
  readonly env?: Readonly<Record<string, string | undefined>>;
  /** The machine's live Hanzo identities with a token for each: the one reader, never a second parse of the CLI's store. */
  readonly hanzoIdentities?: () => Promise<ReadonlyArray<HanzoIdentityReading>>;
}

const failure = (env: UsageEnv, provider: string, error: string): ProviderSnapshot => ({
  provider,
  fetchedAt: env.now().toISOString(),
  source: "none",
  windows: [],
  error,
});

/** Directly read accounts win; a session's own numbers stand in where the direct read failed. */
const merge = (
  read: ReadonlyArray<ProviderSnapshot>,
  local: ReadonlyArray<ProviderSnapshot>,
): ProviderSnapshot[] => {
  const byKey = new Map(local.map((s) => [snapshotKey(s), s]));
  const out = read.map((s) => {
    const l = byKey.get(snapshotKey(s));
    byKey.delete(snapshotKey(s));
    return s.error && l && !l.error ? l : s;
  });
  return [...out, ...byKey.values()];
};

const refreshOne = async (
  env: UsageEnv,
  id: string,
  local: ReadonlyArray<ProviderSnapshot>,
  instances: ReadonlyArray<Instance>,
  quietIfUnconfigured = false,
): Promise<ProviderSnapshot[]> => {
  const p = providerById(id);
  const fetcher = FETCHERS[id];
  const read = fetcher
    ? await fetcher(env, instances).catch((e: unknown) => {
        if (quietIfUnconfigured && e instanceof NotConfigured) return [];
        return [
          failure(
            env,
            id,
            e instanceof NotConfigured || e instanceof Error ? e.message : String(e),
          ),
        ];
      })
    : [];
  const snapshots = merge(read, local);
  if (snapshots.length === 0) {
    if (quietIfUnconfigured) return [];
    snapshots.push(
      failure(
        env,
        id,
        p?.dashboard
          ? "No usage API for this provider; open its dashboard."
          : "No usage API for this provider.",
      ),
    );
  }
  const status = p ? await fetchStatus(env, p) : undefined;
  return status ? snapshots.map((s) => ({ ...s, status })) : snapshots;
};

/** The longest the panel waits for one provider; a slower reader keeps running and lands on a later refresh. */
export const READ_BUDGET_MS = 20_000;

/** Holds the last good snapshot per provider so a failed refresh never blanks the panel. */
export const createUsageService = (
  env: UsageEnv,
  getSettings: () => UsageSettings,
  budgetMs: number = READ_BUDGET_MS,
) => {
  const last = new Map<string, ProviderSnapshot>();
  const reading = new Map<string, Promise<ProviderSnapshot[]>>();

  /** One read per provider at a time, so a slow provider never piles up processes. */
  const budgeted = (
    id: string,
    start: () => Promise<ProviderSnapshot[]>,
  ): Promise<ProviderSnapshot[]> => {
    let read = reading.get(id);
    if (!read) {
      read = start().finally(() => reading.delete(id));
      reading.set(id, read);
    }
    let timer: ReturnType<typeof setTimeout> | undefined;
    const late = new Promise<ProviderSnapshot[]>((resolve) => {
      // @effect-diagnostics-next-line globalTimers:off - a Promise read budget, outside any Effect runtime.
      timer = setTimeout(() => {
        const previous = [...last.values()].filter((s) => s.provider === id);
        resolve(
          previous.length > 0
            ? previous.map((s) => ({ ...s, error: "Still updating; showing the last reading." }))
            : [failure(env, id, "Still reading usage; this provider is slow to answer.")],
        );
      }, budgetMs);
    });
    return Promise.race([read, late]).finally(() => clearTimeout(timer));
  };
  let notified: NotifyState = new Map();
  let cost: ReadonlyArray<CostDay> = [];

  const withHostEnv = (host: HostReadings): UsageEnv => {
    const entries = host.env
      ? Object.entries(host.env).filter(([, v]) => typeof v === "string" && v.trim())
      : [];
    if (entries.length === 0 && !host.hanzoIdentities) return env;
    return {
      ...env,
      ...(entries.length > 0 ? { env: { ...env.env, ...Object.fromEntries(entries) } } : {}),
      ...(host.hanzoIdentities ? { readHanzoIdentities: host.hanzoIdentities } : {}),
    };
  };

  const refresh = async (
    host: HostReadings,
  ): Promise<{ summary: UsageSummary; alerts: LimitAlert[] }> => {
    const settings = getSettings();
    const refreshEnv = withHostEnv(host);
    const enabledIds = CATALOG.map((p) => p.id).filter((id) =>
      isEnabled(
        settings,
        id,
        host.instances.some((i) => i.provider === id),
      ),
    );
    const enabledSet = new Set(enabledIds);
    const autoIds = AUTO_DETECT_PROVIDERS.filter(
      (id) => !enabledSet.has(id) && settings.providers[id]?.enabled !== false,
    );
    const allTargets = [
      ...enabledIds.map((id) => ({ id, quiet: false })),
      ...autoIds.map((id) => ({ id, quiet: true })),
    ];
    const fresh = await Promise.all(
      allTargets.map(({ id, quiet }) =>
        budgeted(id, () =>
          refreshOne(
            refreshEnv,
            id,
            host.local.filter((s) => s.provider === id),
            host.instances.filter((i) => i.provider === id),
            quiet,
          ),
        ),
      ),
    );
    const seen = new Set<string>();
    for (const s of fresh.flat()) {
      const key = snapshotKey(s);
      seen.add(key);
      const prev = last.get(key);
      last.set(
        key,
        s.error && prev && prev.windows.length
          ? { ...prev, error: s.error, ...(s.status ? { status: s.status } : {}) }
          : s,
      );
    }
    // An account that is gone (instance removed, directory deleted) must not linger.
    for (const key of last.keys()) if (!seen.has(key)) last.delete(key);
    cost = host.cost;
    const snapshots = fresh.flat().map((s) => last.get(snapshotKey(s))!);
    const ev = evaluate(notified, snapshots, settings.notifyAtPercent);
    notified = ev.state;
    return {
      summary: { generatedAt: env.now().toISOString(), snapshots, cost },
      alerts: ev.alerts,
    };
  };

  /** The user's "Connect" for a provider whose login is in another app's keychain. */
  const connect = async (
    id: string,
    instances: ReadonlyArray<Instance>,
    extraEnv?: Readonly<Record<string, string | undefined>>,
  ): Promise<ProviderSnapshot[]> => {
    const connector = CONNECTORS[id];
    if (!connector) return [failure(env, id, "This provider has no connect step.")];
    const connectEnv = withHostEnv({
      instances: [],
      local: [],
      cost: [],
      ...(extraEnv ? { env: extraEnv } : {}),
    });
    return [
      ...(await connector(connectEnv, instances).catch((e: unknown) => [
        failure(connectEnv, id, e instanceof Error ? e.message : String(e)),
      ])),
    ];
  };

  /** What a linked desktop reports to the cloud registry: metadata only. */
  const report = (deviceId: string, since: Date): UsageReport => ({
    version: 1,
    deviceId,
    from: since.toISOString(),
    to: env.now().toISOString(),
    cost: cost.filter((c) => c.day >= since.toISOString().slice(0, 10)),
    // Local paths and error text stay on this machine.
    snapshots: [...last.values()].map(({ error: _e, unconfigured: _u, instance, ...rest }) => ({
      ...rest,
      ...(instance && !instance.startsWith("dir:") ? { instance } : {}),
    })),
  });

  return { refresh, report, connect };
};
