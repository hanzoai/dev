export type ShareScope = "private" | "devices" | "team" | "org";

export interface ConnectedEnvironmentInfo {
  id: string;
  label: string;
  kind: "local" | "remote" | "cloud";
  online: boolean;
  origin?: string;
}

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

export function parseDeviceModelId(id: string | null | undefined): ParsedDeviceModel | null;
export function synthesizeWebDeviceModels(
  devices: readonly WebTeamDevice[],
): Array<Record<string, unknown>>;
export const synthesizeDeviceModels: typeof synthesizeWebDeviceModels;
export function extractWebConnectedProviders(
  connectionsPayload: unknown,
  accountsPayload?: unknown,
): Set<string>;
export const extractConnectedProviders: typeof extractWebConnectedProviders;
export function clearWebTeamAiCache(): void;
export const clearTeamAiCache: typeof clearWebTeamAiCache;
export function mergeTeamAndConnectedModels(
  existing: unknown,
  opts: {
    apiBase: string;
    fetcher: typeof fetch;
    token: string;
    org: string | null;
  },
): Promise<unknown>;
export function probeCloudLinkedDeviceRuntime(opts: {
  apiBase: string;
  fetcher: typeof fetch;
  token: () => Promise<string>;
  org?: string | null;
  onEnvironments?: (envs: ConnectedEnvironmentInfo[]) => void;
}): Promise<ConnectedMachineRuntime | null>;
export function dispatchDeviceChatCompletion(
  rawBody: string | null | undefined,
  opts: {
    apiBase: string;
    fetcher: typeof fetch;
    token: string;
    org: string | null;
    signal?: AbortSignal | null;
  },
): Promise<Response | null>;

export * from "./cloud-chat.js";

export function isEnsoModel(slug: string): boolean;
export function ensoModelGap(slug: string): number;
export function ensoRingDot(effort: string | null | undefined): boolean;
export function writesReplies(input: {
  readonly outputs?: ReadonlyArray<string> | undefined;
  readonly endpoint?: string | undefined;
}): boolean;
export function buildHanzoApiHeaders(input: {
  readonly accessToken: string;
  readonly orgId?: string | null | undefined;
}): Record<string, string>;
export function isEnsoFreeModel(id: string, label?: string | null): boolean;
export function isLocalEngineInstanceId(instanceId: string): boolean;
export const DEFAULT_MODEL: string;
export const PROVIDER_DISPLAY_NAMES: Readonly<Record<string, string | undefined>>;
