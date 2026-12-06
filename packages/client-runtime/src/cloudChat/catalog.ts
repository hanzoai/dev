/**
 * The `/v1/models` catalog as the provider list the model picker already renders. Without an
 * environment there is no server config, so the catalog stands in for one: the same providers,
 * groups (Enso, Hanzo, Claude, Codex, ...) and effort panel as a thread's picker.
 */
import {
  DEFAULT_SERVER_SETTINGS,
  ProviderDriverKind,
  ProviderInstanceId,
  type ModelSelection,
  type ServerConfig,
  type ServerProvider,
  type ServerProviderModel,
} from "@hanzo/dev-contracts";
import { HANZO_REASONING_CAPABILITIES, isEnsoFreeModel } from "@hanzo/dev-shared/model";

import type { CloudChatModel } from "./api.ts";
import { isLocalChatSlug, LOCAL_CHAT_DRIVER, localChatSlug, type LocalChatModel } from "./local.ts";

const REASONING_EFFORT_ID = "reasoningEffort";

/** The catalog's owner names that stand for a provider the picker already knows. */
const OWNERS: Readonly<Record<string, string>> = {
  anthropic: "claudeAgent",
  openai: "codex",
  xai: "grok",
  "x-ai": "grok",
  google: "antigravity",
  gemini: "antigravity",
  ollama: "ollama",
  local: LOCAL_CHAT_DRIVER,
  "hanzo-local": LOCAL_CHAT_DRIVER,
  openrouter: "openrouter",
  hanzo: "hanzo",
  hanzoai: "hanzo",
  zoo: "zoo",
  "zoo-labs": "zoo",
  zoolabs: "zoo",
  zen: "zoo",
  zenlm: "zoo",
};

const FAMILIES: ReadonlyArray<{ readonly driver: string; readonly pattern: RegExp }> = [
  { driver: "zoo", pattern: /^(zoo\/|zooai\/|zenlm\/)?zen(\d|[-_]|$)/i },
  { driver: "claudeAgent", pattern: /^(anthropic\/)?claude/i },
  { driver: "codex", pattern: /^(openai\/)?(gpt|o\d|codex)/i },
  { driver: "grok", pattern: /^(xai\/)?grok/i },
  { driver: "antigravity", pattern: /^(google\/)?gemini/i },
];

const slug = (value: string) =>
  value
    .toLowerCase()
    .replace(/[^a-z0-9]+/g, "-")
    .replace(/^-+|-+$/g, "");

/**
 * The provider a catalog model belongs to: the catalog's own owner when it names one, else a guess
 * from the model id. Hanzo's families and unknown models are Hanzo's.
 */
export function cloudChatDriver(model: CloudChatModel): string {
  const owner = model.provider === undefined ? "" : slug(model.provider);
  if (owner !== "") return OWNERS[owner] ?? owner;
  return FAMILIES.find((family) => family.pattern.test(model.id))?.driver ?? "hanzo";
}

const KNOWN_DRIVERS: Readonly<Record<string, true>> = {
  hanzo: true,
  zoo: true,
  claudeAgent: true,
  codex: true,
  grok: true,
  antigravity: true,
  ollama: true,
  local: true,
  openrouter: true,
};

const CHECKED_AT = "1970-01-01T00:00:00.000Z";

export interface CloudChatProvidersOptions {
  /** Group all remote catalog models under one "Hanzo Cloud" tab (Enso -> Local device -> Hanzo Cloud). */
  readonly unifiedCloud?: boolean | undefined;
  /** Always surface the Local device tab even before local models finish loading. */
  readonly includeLocal?: boolean | undefined;
  /** Real workspace/account skills exposed in the composer `/` and `$` menus. */
  readonly skills?: ServerProvider["skills"] | undefined;
}

/** The "Local device" group: local Hanzo node (hanzod / Local Zen) models on this device. */
function localProvider(
  models: ReadonlyArray<LocalChatModel>,
  skills: ServerProvider["skills"] = [],
): ServerProvider {
  return {
    instanceId: ProviderInstanceId.make(LOCAL_CHAT_DRIVER),
    driver: ProviderDriverKind.make(LOCAL_CHAT_DRIVER),
    displayName: "Local device",
    enabled: true,
    installed: true,
    version: null,
    status: "ready",
    auth: { status: "authenticated" },
    checkedAt: CHECKED_AT,
    models: (models.length > 0 ? models : [{ id: "", engine: undefined }]).map((model) => ({
      slug: localChatSlug(model.id),
      name: model.id === "" ? "Local Zen (Hanzo Node)" : model.id,
      ...(model.engine === undefined ? {} : { subProvider: model.engine }),
      isCustom: false,
      isDefault: false,
      capabilities: null,
    })),
    slashCommands: [],
    skills,
  };
}

/**
 * Cloud providers from the catalog, plus the Local device group when local models are present.
 * When `options.unifiedCloud` is set (hero composer), orders tabs as:
 *   Enso (anchored at top) -> Local device -> Hanzo Cloud (with all Hanzo Cloud models underneath).
 */
export function cloudChatProviders(
  models: ReadonlyArray<CloudChatModel>,
  local?: ReadonlyArray<LocalChatModel>,
  options?: CloudChatProvidersOptions,
): ReadonlyArray<ServerProvider> {
  const skills = options?.skills ?? [];
  if (options?.unifiedCloud) {
    const cloudModels: ServerProviderModel[] = [];
    const catalogLocalModels: LocalChatModel[] = [];
    for (const [index, model] of models.entries()) {
      if (isEnsoFreeModel(model.id, model.label)) continue;
      const driver = cloudChatDriver(model);
      if (driver === LOCAL_CHAT_DRIVER) {
        catalogLocalModels.push({ id: model.id, engine: "Hanzo Engine" });
        continue;
      }
      cloudModels.push({
        slug: model.id,
        name: model.label,
        ...(model.provider ? { subProvider: model.provider } : {}),
        isCustom: false,
        isDefault: index === 0,
        capabilities:
          driver === "hanzo" || driver === "zoo" ? HANZO_REASONING_CAPABILITIES : null,
      });
    }
    const mergedLocal = [...(local ?? []), ...catalogLocalModels];
    const cloudProvider: ServerProvider = {
      instanceId: ProviderInstanceId.make("hanzo"),
      driver: ProviderDriverKind.make("hanzo"),
      displayName: "Hanzo Cloud",
      enabled: true,
      installed: true,
      version: null,
      status: "ready",
      auth: { status: "authenticated" },
      checkedAt: CHECKED_AT,
      models: cloudModels,
      slashCommands: [],
      skills,
    };
    const showLocal = options.includeLocal || mergedLocal.length > 0 || local !== undefined;
    return showLocal ? [localProvider(mergedLocal, skills), cloudProvider] : [cloudProvider];
  }

  const byDriver = new Map<string, ServerProviderModel[]>();
  const owners = new Map<string, string>();
  for (const [index, model] of models.entries()) {
    if (isEnsoFreeModel(model.id, model.label)) continue;
    const driver = cloudChatDriver(model);
    const list = byDriver.get(driver) ?? [];
    if (!owners.has(driver) && model.provider !== undefined) owners.set(driver, model.provider);
    list.push({
      slug: model.id,
      name: model.label,
      isCustom: false,
      isDefault: index === 0,
      // Hanzo and Zoo Zen models take an effort here; the chat route forwards it as-is.
      capabilities: driver === "hanzo" || driver === "zoo" ? HANZO_REASONING_CAPABILITIES : null,
    });
    byDriver.set(driver, list);
  }
  const cloud: ServerProvider[] = [...byDriver.entries()].map(([driver, providerModels]) => ({
    instanceId: ProviderInstanceId.make(driver),
    driver: ProviderDriverKind.make(driver),
    // A provider the picker does not know is named as the catalog names it.
    ...(driver in KNOWN_DRIVERS || owners.get(driver) === undefined
      ? {}
      : { displayName: owners.get(driver) }),
    enabled: true,
    installed: true,
    version: null,
    status: "ready",
    auth: { status: "authenticated" },
    checkedAt: CHECKED_AT,
    models: providerModels,
    slashCommands: [],
    skills,
  }));
  return local === undefined ? cloud : [...cloud, localProvider(local, skills)];
}

/**
 * The catalog as the server config the thread composer reads. Only providers and the defaults
 * the composer consults exist; nothing here describes a machine, so it advertises no capabilities.
 */
export function cloudChatServerConfig(
  models: ReadonlyArray<CloudChatModel>,
  local?: ReadonlyArray<LocalChatModel>,
): ServerConfig {
  return {
    environment: { capabilities: {} },
    // Settings decide whether an instance is on; the Local group has none by default.
    settings:
      local === undefined
        ? DEFAULT_SERVER_SETTINGS
        : {
            ...DEFAULT_SERVER_SETTINGS,
            providerInstances: {
              ...DEFAULT_SERVER_SETTINGS.providerInstances,
              [LOCAL_CHAT_DRIVER]: {
                driver: ProviderDriverKind.make(LOCAL_CHAT_DRIVER),
                enabled: true,
              },
            },
          },
    providers: cloudChatProviders(models, local),
  } as unknown as ServerConfig;
}

/** The picker's selection for a chat model, carrying its effort when one is set. */
export function cloudChatSelection(
  models: ReadonlyArray<CloudChatModel>,
  modelId: string,
  effort: string | null,
  options?: { readonly unifiedCloud?: boolean | undefined },
): ModelSelection {
  const rawDriver = isLocalChatSlug(modelId)
    ? LOCAL_CHAT_DRIVER
    : cloudChatDriver(
        models.find((model) => model.id === modelId) ?? { id: modelId, label: modelId },
      );
  const driver = options?.unifiedCloud && rawDriver !== LOCAL_CHAT_DRIVER ? "hanzo" : rawDriver;
  const instanceId = ProviderInstanceId.make(driver);
  return effort === null || (rawDriver !== "hanzo" && rawDriver !== "zoo")
    ? { instanceId, model: modelId }
    : { instanceId, model: modelId, options: [{ id: REASONING_EFFORT_ID, value: effort }] };
}

/** The effort a selection carries, if any. */
export function cloudChatEffort(selection: ModelSelection): string | null {
  const value = selection.options?.find((option) => option.id === REASONING_EFFORT_ID)?.value;
  return typeof value === "string" ? value : null;
}

const INPUT_KINDS = {
  image: ["image", "images", "vision"],
  file: ["file", "files", "pdf", "document", "documents"],
} as const;

/**
 * Whether the model reads this kind of input. A catalog that does not list inputs for a model
 * says nothing against it, so the model is tried.
 */
export function cloudChatAcceptsInput(model: CloudChatModel | undefined, kind: "image" | "file") {
  if (model?.inputs === undefined) return true;
  const accepted: ReadonlyArray<string> = INPUT_KINDS[kind];
  return model.inputs.some((input) => accepted.includes(input.toLowerCase()));
}
