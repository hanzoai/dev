// @effect-diagnostics globalDate:off globalFetch:off globalTimers:off -- Cross-platform client runtime shared across Web, Desktop, Mobile, and CLI.
/**
 * Unified host bridge for linked devices, local private AI, org-connected providers,
 * and team-shared AI models (`GET /v1/devices?scope=team`, `GET /v1/ai/connections`,
 * `GET /v1/machines/accounts?scope=team`, `POST /v1/devices/{id}/dispatch`).
 */

export interface ConnectedEnvironmentInfo {
  id: string;
  label: string;
  kind: "local" | "remote" | "cloud";
  online: boolean;
  origin?: string;
}

export type ShareScope = "private" | "devices" | "team" | "org";

export interface WebDeviceProvider {
  provider: string;
  instance: string;
  kind?: string;
  state?: string;
  plan?: string;
  shared?: boolean;
  share_scope?: ShareScope;
  models?: string[];
}

export interface WebTeamDevice {
  id: string;
  kind?: string;
  name: string;
  os?: string;
  arch?: string;
  version?: string;
  state: "online" | "offline" | "revoked";
  routable?: boolean;
  last_seen?: string;
  linked_at?: string;
  zap?: string;
  share_scope?: ShareScope;
  owned?: boolean;
  owner_label?: string;
  providers?: WebDeviceProvider[];
}

export interface ParsedDeviceModel {
  scope: "device" | "team";
  deviceId: string;
  provider: string;
  model: string;
}

export interface ConnectedMachineRuntime {
  kind: "machine";
  id: string;
  label: string;
  zap: string;
  token: () => Promise<string>;
}

const VALID_SCOPES = new Set<ShareScope>(["private", "devices", "team", "org"]);

const PROVIDER_ALIASES: Record<string, readonly string[]> = {
  anthropic: ["anthropic", "claude"],
  claude: ["anthropic", "claude"],
  openai: ["openai", "chatgpt", "codex"],
  chatgpt: ["openai", "chatgpt"],
  codex: ["openai", "codex"],
  google: ["google", "gemini", "vertex"],
  gemini: ["google", "gemini"],
  deepseek: ["deepseek"],
  xai: ["x-ai", "xai", "grok"],
  "x-ai": ["x-ai", "xai", "grok"],
  grok: ["x-ai", "xai", "grok"],
  mistral: ["mistralai", "mistral"],
  mistralai: ["mistralai", "mistral"],
  meta: ["meta-llama", "meta"],
  "meta-llama": ["meta-llama", "meta"],
  cohere: ["cohere"],
  perplexity: ["perplexity"],
  qwen: ["qwen", "alibaba"],
  openrouter: ["openrouter"],
  groq: ["groq"],
  together: ["together"],
  fireworks: ["fireworks"],
};

function addAliases(target: Set<string>, raw: unknown): void {
  const clean = typeof raw === "string" ? raw.trim().toLowerCase().replace(/^~/, "") : "";
  if (!clean) return;
  target.add(clean);
  const aliases = PROVIDER_ALIASES[clean];
  if (aliases) {
    for (const a of aliases) target.add(a);
  }
}

export function parseDeviceModelId(id: string | null | undefined): ParsedDeviceModel | null {
  if (!id || typeof id !== "string") return null;
  const first = id.indexOf(":");
  if (first <= 0) return null;
  const scope = id.slice(0, first);
  if (scope !== "device" && scope !== "team") return null;
  const second = id.indexOf(":", first + 1);
  if (second <= first + 1) return null;
  const third = id.indexOf(":", second + 1);
  if (third <= second + 1) return null;
  const deviceId = id.slice(first + 1, second).trim();
  const provider = id.slice(second + 1, third).trim();
  const model = id.slice(third + 1).trim();
  if (!deviceId || !provider || !model) return null;
  return { scope, deviceId, provider, model };
}

function readHeader(headers: HeadersInit | undefined, name: string): string | null {
  if (!headers) return null;
  const target = name.toLowerCase();
  if (headers instanceof Headers) return headers.get(name);
  if (Array.isArray(headers)) {
    for (const [k, v] of headers) {
      if (k.toLowerCase() === target) return v;
    }
    return null;
  }
  for (const [k, v] of Object.entries(headers)) {
    if (k.toLowerCase() === target && typeof v === "string") return v;
  }
  return null;
}

const WEB_TOKEN_KEY = "hanzo_iam_access_token";
const WEB_ORG_KEY = "hanzo_iam_current_org";

function bearerFromHeaders(headers: HeadersInit | undefined): string | null {
  const auth = readHeader(headers, "authorization");
  if (auth && /^Bearer\s+/i.test(auth)) return auth.replace(/^Bearer\s+/i, "").trim() || null;
  return null;
}

function storedWebValue(key: string): string | null {
  try {
    if (typeof window === "undefined") return null;
    return window.localStorage.getItem(key) || window.sessionStorage.getItem(key) || null;
  } catch {
    return null;
  }
}

/** The hosted session's bearer: an `Authorization` header, else the one key the host stores it under. */
export function readWebBearerToken(headers?: HeadersInit): string | null {
  return bearerFromHeaders(headers) ?? storedWebValue(WEB_TOKEN_KEY);
}

/** The hosted session's bearer, fresh: a header, else the host's own `__hanzoGetAccessToken`, else the stored one. */
export async function readWebAccessToken(headers?: HeadersInit): Promise<string | null> {
  const given = bearerFromHeaders(headers);
  if (given) return given;
  try {
    if (typeof window !== "undefined") {
      const host = (
        window as unknown as {
          __hanzoGetAccessToken?: () => string | null | Promise<string | null>;
        }
      ).__hanzoGetAccessToken;
      const token = await host?.();
      if (token) return token;
    }
  } catch {
    // The host's getter failing leaves the stored token.
  }
  return readWebBearerToken(headers);
}

export function readWebOrgId(headers?: HeadersInit): string | null {
  return readHeader(headers, "x-org-id") || storedWebValue(WEB_ORG_KEY);
}

function normalizeDevice(raw: WebTeamDevice): WebTeamDevice {
  const scope =
    typeof raw.share_scope === "string" && VALID_SCOPES.has(raw.share_scope)
      ? raw.share_scope
      : raw.providers?.some((p) => p.shared)
        ? "devices"
        : "private";
  return {
    ...raw,
    name: raw.name?.trim() || raw.id,
    owned: typeof raw.owned === "boolean" ? raw.owned : true,
    share_scope: scope,
    providers: Array.isArray(raw.providers) ? raw.providers : [],
  };
}

export function synthesizeWebDeviceModels(
  devices: readonly WebTeamDevice[],
): Array<Record<string, unknown>> {
  const out: Array<Record<string, unknown>> = [];
  const seen = new Set<string>();
  for (const raw of devices) {
    if (!raw?.id) continue;
    const device = normalizeDevice(raw);
    if (device.state !== "online") continue;
    const owned = device.owned !== false;
    if (!owned && device.share_scope !== "team" && device.share_scope !== "org") continue;

    const scope: "device" | "team" = owned ? "device" : "team";
    const ownerGroup = owned
      ? `My Devices · ${device.name}`
      : `Team · ${device.owner_label?.trim() || "Teammate"} (${device.name})`;

    for (const p of device.providers ?? []) {
      const providerName = (p.provider ?? "").trim();
      if (!providerName) continue;
      const pState = (p.state ?? "").toLowerCase();
      if (pState === "revoked" || pState === "error" || pState === "needs_login") continue;

      const models = Array.isArray(p.models)
        ? p.models.map((m) => (typeof m === "string" ? m.trim() : "")).filter(Boolean)
        : [];
      if (models.length > 0) {
        for (const modelName of models) {
          const id = `${scope}:${device.id}:${providerName}:${modelName}`;
          if (seen.has(id)) continue;
          seen.add(id);
          out.push({
            id,
            object: "model",
            name: modelName,
            owned_by: ownerGroup,
            class: "ours",
            inputs: ["text"],
            outputs: ["text"],
            description: owned
              ? `Private local AI on ${device.name} (${providerName})`
              : `Shared team AI on ${device.name} (${providerName})`,
          });
        }
        continue;
      }

      const pScope = p.share_scope ?? device.share_scope;
      const sharedOk = owned
        ? Boolean(p.shared) ||
          pScope === "devices" ||
          pScope === "team" ||
          pScope === "org" ||
          p.kind === "local_ai"
        : pScope === "team" || pScope === "org";
      if (device.routable && sharedOk) {
        const instance = (p.instance ?? "").trim() || providerName;
        const id = `${scope}:${device.id}:${providerName}:${instance}`;
        if (seen.has(id)) continue;
        seen.add(id);
        out.push({
          id,
          object: "model",
          name: p.plan ? `${providerName} (${p.plan})` : providerName,
          owned_by: ownerGroup,
          class: "ours",
          inputs: ["text"],
          outputs: ["text"],
          description: owned
            ? `Private local AI on ${device.name} (${providerName})`
            : `Shared team AI on ${device.name} (${providerName})`,
        });
      }
    }
  }
  return out;
}

export function extractWebConnectedProviders(
  connectionsPayload: unknown,
  accountsPayload?: unknown,
): Set<string> {
  const connected = new Set<string>();
  const conns = Array.isArray(connectionsPayload)
    ? connectionsPayload
    : connectionsPayload && typeof connectionsPayload === "object"
      ? ((
          connectionsPayload as { connections?: unknown[]; providers?: unknown[]; data?: unknown[] }
        ).connections ??
        (connectionsPayload as { providers?: unknown[] }).providers ??
        (connectionsPayload as { data?: unknown[] }).data ??
        [])
      : [];
  for (const item of conns) {
    if (!item || typeof item !== "object") continue;
    const c = item as Record<string, unknown>;
    const st = typeof c.status === "string" ? c.status.toLowerCase() : "";
    const ok =
      c.connected === true ||
      c.active === true ||
      c.enabled === true ||
      st === "connected" ||
      st === "active" ||
      st === "ready";
    if (ok) addAliases(connected, c.provider ?? c.slug ?? c.id ?? c.name);
  }
  const accts = Array.isArray(accountsPayload)
    ? accountsPayload
    : accountsPayload && typeof accountsPayload === "object"
      ? ((accountsPayload as { accounts?: unknown[] }).accounts ?? [])
      : [];
  for (const item of accts) {
    if (!item || typeof item !== "object") continue;
    const a = item as Record<string, unknown>;
    if (a.kind !== "key") continue;
    const owned = a.owned !== false;
    const shared = a.share_scope === "team" || a.share_scope === "org";
    if (owned || shared) addAliases(connected, a.provider);
  }
  return connected;
}

function matchesConnectedProvider(
  row: Record<string, unknown>,
  connected: ReadonlySet<string>,
): boolean {
  if (connected.size === 0) return false;
  const owner =
    typeof row.owned_by === "string" ? row.owned_by.trim().toLowerCase().replace(/^~/, "") : "";
  if (owner && connected.has(owner)) return true;
  const id = typeof row.id === "string" ? row.id.trim().toLowerCase() : "";
  const slash = id.indexOf("/");
  if (slash > 0 && connected.has(id.slice(0, slash))) return true;
  if (id.startsWith("claude") && connected.has("anthropic")) return true;
  if (
    (id.startsWith("gpt-") || id.startsWith("o1") || id.startsWith("o3") || id.startsWith("o4")) &&
    connected.has("openai")
  )
    return true;
  if (id.startsWith("gemini") && connected.has("google")) return true;
  if (id.startsWith("deepseek") && connected.has("deepseek")) return true;
  if (id.startsWith("grok") && (connected.has("x-ai") || connected.has("xai"))) return true;
  if (id.startsWith("mistral") && (connected.has("mistralai") || connected.has("mistral")))
    return true;
  return false;
}

interface TeamAiCache {
  key: string;
  at: number;
  models: Array<Record<string, unknown>>;
  connectedProviders: Set<string>;
  deviceNames: Map<string, string>;
}

const CACHE_TTL_MS = 30_000;
let teamAiCache: TeamAiCache | null = null;
let teamAiInflight: { key: string; promise: Promise<TeamAiCache> } | null = null;

export function clearWebTeamAiCache(): void {
  teamAiCache = null;
  teamAiInflight = null;
}

async function readJsonSafe<T>(
  fetcher: typeof fetch,
  url: string,
  headers: Record<string, string>,
  timeoutMs = 2500,
): Promise<T | null> {
  const ctrl = new AbortController();
  const timer = setTimeout(() => ctrl.abort(), timeoutMs);
  try {
    const res = await fetcher(url, { headers, signal: ctrl.signal });
    if (!res.ok) return null;
    return (await res.json()) as T;
  } catch {
    return null;
  } finally {
    clearTimeout(timer);
  }
}

async function loadTeamAiCache(
  apiBase: string,
  fetcher: typeof fetch,
  token: string,
  orgId: string | null,
): Promise<TeamAiCache> {
  const base = apiBase.replace(/\/+$/, "");
  const key = `${base}|${token.slice(-16)}|${orgId ?? ""}`;
  if (teamAiCache && teamAiCache.key === key && Date.now() - teamAiCache.at < CACHE_TTL_MS) {
    return teamAiCache;
  }
  if (teamAiInflight && teamAiInflight.key === key) {
    return teamAiInflight.promise;
  }

  const headers: Record<string, string> = {
    Authorization: `Bearer ${token}`,
    ...(orgId ? { "X-Org-Id": orgId } : {}),
  };

  const promise = (async (): Promise<TeamAiCache> => {
    const [devicesRes, connectionsRes, accountsRes] = await Promise.all([
      readJsonSafe<{ devices?: WebTeamDevice[]; machines?: WebTeamDevice[] }>(
        fetcher,
        `${base}/v1/devices?scope=team`,
        headers,
      ),
      readJsonSafe<unknown>(fetcher, `${base}/v1/ai/connections`, headers),
      readJsonSafe<unknown>(fetcher, `${base}/v1/machines/accounts?scope=team`, headers),
    ]);
    const rawDevices = devicesRes?.devices ?? devicesRes?.machines ?? [];
    const devices = Array.isArray(rawDevices) ? rawDevices.map(normalizeDevice) : [];
    const deviceNames = new Map<string, string>();
    for (const d of devices) {
      if (d.id) deviceNames.set(d.id, d.name);
    }
    const entry: TeamAiCache = {
      key,
      at: Date.now(),
      models: synthesizeWebDeviceModels(devices),
      connectedProviders: extractWebConnectedProviders(connectionsRes, accountsRes),
      deviceNames,
    };
    teamAiCache = entry;
    return entry;
  })();

  teamAiInflight = { key, promise };
  try {
    return await promise;
  } finally {
    if (teamAiInflight?.promise === promise) teamAiInflight = null;
  }
}

/**
 * Merge linked personal devices, team-shared local AI models, and org-connected
 * provider rows into a `/v1/models` response body. Marks connected org provider
 * rows with `class: 'ours'` so `@hanzo/app` surfaces them directly in Composer.
 */
export async function mergeTeamAndConnectedModels(
  catalogBody: unknown,
  opts: {
    apiBase: string;
    fetcher: typeof fetch;
    token: string | null;
    org: string | null;
  },
): Promise<unknown> {
  if (!opts.token || !catalogBody || typeof catalogBody !== "object") return catalogBody;
  const obj = catalogBody as Record<string, unknown>;
  const listKey = Array.isArray(obj.data) ? "data" : Array.isArray(obj.models) ? "models" : null;
  if (!listKey) return catalogBody;

  const teamData = await loadTeamAiCache(opts.apiBase, opts.fetcher, opts.token, opts.org);
  const existing = obj[listKey] as Array<Record<string, unknown>>;
  const mapped = existing.map((row) => {
    if (
      row &&
      typeof row === "object" &&
      row.class !== "ours" &&
      matchesConnectedProvider(row, teamData.connectedProviders)
    ) {
      return { ...row, class: "ours" };
    }
    return row;
  });

  if (teamData.models.length === 0) {
    return { ...obj, [listKey]: mapped };
  }
  const seen = new Set(mapped.map((m) => String(m?.id ?? "")));
  const extra = teamData.models.filter((m) => !seen.has(String(m.id ?? "")));
  return { ...obj, [listKey]: [...mapped, ...extra] };
}

/**
 * Discover an online routable linked device or team GPU machine via
 * `GET ${apiBase}/v1/devices?scope=team` when running on public web (`hanzo.app`)
 * and signed in, without ever probing `127.0.0.1:3690`.
 */
export async function probeCloudLinkedDeviceRuntime(
  apiBase: string,
  getToken: () => string | null,
  getOrg: () => string | null,
  fetcher: typeof fetch = globalThis.fetch,
): Promise<ConnectedMachineRuntime | null> {
  const token = getToken() || (await readWebAccessToken());
  if (!token) return null;
  const orgId = getOrg() || readWebOrgId();
  const base = apiBase.replace(/\/+$/, "");
  const headers: Record<string, string> = {
    Authorization: `Bearer ${token}`,
    ...(orgId ? { "X-Org-Id": orgId } : {}),
  };

  const payload = await readJsonSafe<{ devices?: WebTeamDevice[]; machines?: WebTeamDevice[] }>(
    fetcher,
    `${base}/v1/devices?scope=team`,
    headers,
    2500,
  );
  const rawList = payload?.devices ?? payload?.machines ?? [];
  if (!Array.isArray(rawList) || rawList.length === 0) return null;
  const devices = rawList.map(normalizeDevice);

  if (typeof window !== "undefined") {
    const envs: ConnectedEnvironmentInfo[] = devices
      .filter((d) => d.state !== "revoked")
      .map((d) => ({
        id: d.id,
        label: d.owned === false && d.owner_label ? `${d.name} (${d.owner_label})` : d.name,
        kind: "remote" as const,
        online: d.state === "online",
        ...(d.zap === undefined ? {} : { origin: d.zap }),
      }));
    if (envs.length > 0) {
      (window as unknown as Record<string, unknown>).__hanzoConnectedEnvs = envs;
    }
  }

  const routableOnline = devices.filter(
    (d) =>
      d.state === "online" &&
      Boolean(d.routable) &&
      typeof d.zap === "string" &&
      d.zap.trim().length > 0 &&
      (d.owned !== false || d.share_scope === "team" || d.share_scope === "org"),
  );
  const chosen = routableOnline.find((d) => d.owned !== false) ?? routableOnline[0];
  if (chosen === undefined) return null;
  const label =
    chosen.owned === false && chosen.owner_label
      ? `${chosen.name} (${chosen.owner_label})`
      : chosen.name;

  return {
    kind: "machine",
    id: chosen.id,
    label,
    zap: chosen.zap!.trim().replace(/\/+$/, ""),
    token: async () => getToken() || (await readWebAccessToken()) || "",
  };
}

function offlineResponse(label: string, status = 503): Response {
  return new Response(
    JSON.stringify({
      error: {
        message: `${label} is offline — pick another model or reconnect the device`,
        type: "device_offline",
      },
    }),
    { status, headers: { "Content-Type": "application/json" } },
  );
}

/**
 * Intercept `POST /v1/chat/completions` for `device:*` or `team:*` models:
 * acquires a lease via `POST /v1/devices/{id}/dispatch`, streams from
 * `{zap}/v1/local-ai/chat`, and releases the lease on completion or error.
 * Returns `null` for non-device models so normal cloud chat continues.
 */
export async function dispatchDeviceChatCompletion(
  rawBody: string,
  opts: {
    apiBase: string;
    fetcher: typeof fetch;
    token: string | null;
    org: string | null;
    signal?: AbortSignal | null;
  },
): Promise<Response | null> {
  let payload: Record<string, unknown>;
  try {
    payload = JSON.parse(rawBody) as Record<string, unknown>;
  } catch {
    return null;
  }
  const parsed = parseDeviceModelId(typeof payload?.model === "string" ? payload.model : null);
  if (!parsed) return null;

  const base = opts.apiBase.replace(/\/+$/, "");
  const label = teamAiCache?.deviceNames.get(parsed.deviceId) || parsed.deviceId;
  const authHeaders: Record<string, string> = {
    "Content-Type": "application/json",
    ...(opts.token ? { Authorization: `Bearer ${opts.token}` } : {}),
    ...(opts.org ? { "X-Org-Id": opts.org } : {}),
  };

  let leaseResp: { zap?: string; provider?: string; instance?: string; lease?: string } | null =
    null;
  try {
    const res = await opts.fetcher(
      `${base}/v1/devices/${encodeURIComponent(parsed.deviceId)}/dispatch`,
      {
        method: "POST",
        headers: authHeaders,
        body: JSON.stringify({ provider: parsed.provider, instance: parsed.model }),
        signal: opts.signal ?? null,
      },
    );
    if (!res.ok) {
      if (res.status === 401 || res.status === 403) {
        return new Response(
          JSON.stringify({
            error: {
              message: `Not authorized to use ${label} (${res.status}).`,
              type: "auth_error",
            },
          }),
          { status: res.status, headers: { "Content-Type": "application/json" } },
        );
      }
      return offlineResponse(label);
    }
    leaseResp = (await res.json()) as {
      zap?: string;
      provider?: string;
      instance?: string;
      lease?: string;
    };
  } catch {
    return offlineResponse(label);
  }

  const zapBase = (leaseResp?.zap ?? "").trim().replace(/\/+$/, "");
  if (!zapBase) return offlineResponse(label);

  let released = false;
  const releaseLease = () => {
    if (released || !leaseResp?.lease) return;
    released = true;
    void opts
      .fetcher(
        `${base}/v1/devices/${encodeURIComponent(parsed.deviceId)}/dispatch/${encodeURIComponent(leaseResp.lease)}`,
        {
          method: "DELETE",
          headers: {
            ...(opts.token ? { Authorization: `Bearer ${opts.token}` } : {}),
            ...(opts.org ? { "X-Org-Id": opts.org } : {}),
          },
        },
      )
      .catch(() => {});
  };

  let upstream: Response;
  try {
    upstream = await opts.fetcher(`${zapBase}/v1/local-ai/chat`, {
      method: "POST",
      headers: {
        ...authHeaders,
        ...(leaseResp.lease ? { "X-Hanzo-Lease": leaseResp.lease } : {}),
      },
      body: JSON.stringify({
        ...payload,
        model: parsed.model,
        provider: leaseResp.provider ?? parsed.provider,
        instance: leaseResp.instance ?? parsed.model,
      }),
      signal: opts.signal ?? null,
    });
  } catch {
    releaseLease();
    return offlineResponse(label);
  }

  if (!upstream.ok) {
    releaseLease();
    if (
      upstream.status === 404 ||
      upstream.status === 502 ||
      upstream.status === 503 ||
      upstream.status === 504
    ) {
      return offlineResponse(label);
    }
    return upstream;
  }

  if (!upstream.body) {
    releaseLease();
    return upstream;
  }

  const reader = upstream.body.getReader();
  const wrapped = new ReadableStream<Uint8Array>({
    async pull(controller) {
      try {
        const { value, done } = await reader.read();
        if (done) {
          releaseLease();
          controller.close();
          return;
        }
        controller.enqueue(value);
      } catch (err) {
        releaseLease();
        controller.error(err);
      }
    },
    cancel(reason) {
      releaseLease();
      return reader.cancel(reason);
    },
  });

  return new Response(wrapped, {
    status: upstream.status,
    statusText: upstream.statusText,
    headers: upstream.headers,
  });
}

// Canonical cross-platform aliases (same implementation across Web, Desktop, Mobile, CLI).
export const synthesizeDeviceModels = synthesizeWebDeviceModels;
export const extractConnectedProviders = extractWebConnectedProviders;
export const clearTeamAiCache = clearWebTeamAiCache;
