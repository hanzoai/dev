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
  qwen: "qwen",
  alibaba: "qwen",
  dashscope: "qwen",
  zoo: "zoo",
  "zoo-labs": "zoo",
  zoolabs: "zoo",
  zen: "zoo",
  zenlm: "zoo",
};

const FAMILIES: ReadonlyArray<{ readonly driver: string; readonly pattern: RegExp }> = [
  { driver: "zoo", pattern: /^(zoo\/|zooai\/|zenlm\/)?zen(\d|[-_]|$)/i },
  { driver: "qwen", pattern: /^(alibaba\/|qwen\/)?qwen/i },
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
  const rawId = model.id.trim();
  if (
    rawId.startsWith("local:") ||
    rawId.startsWith("device:") ||
    rawId.startsWith("team:")
  ) {
    return LOCAL_CHAT_DRIVER;
  }
  const rawProvider = model.provider?.trim() ?? "";
  if (/^(my devices|team\s*·|local\b|hanzo-local|lm\s*studio|lmstudio)/i.test(rawProvider)) {
    return LOCAL_CHAT_DRIVER;
  }
  const owner = rawProvider === "" ? "" : slug(rawProvider);
  const resolvedOwner = owner !== "" ? (OWNERS[owner] ?? owner) : "";
  if (resolvedOwner === LOCAL_CHAT_DRIVER) return LOCAL_CHAT_DRIVER;
  // Zen / Zoo Labs models always group under Zoo Labs (even when catalog tags owned_by: "hanzo").
  if (
    (resolvedOwner === "" || resolvedOwner === "hanzo") &&
    /^(zoo\/|zooai\/|zenlm\/|hanzo\/)?zen(\d|[-_]|$)/i.test(rawId)
  ) {
    return "zoo";
  }
  // Qwen models group under Qwen (even when catalog tags owned_by: "hanzo" or omits owner).
  if ((resolvedOwner === "" || resolvedOwner === "hanzo") && /^(alibaba\/|qwen\/)?qwen/i.test(rawId)) {
    return "qwen";
  }
  if (resolvedOwner !== "") return resolvedOwner;
  return FAMILIES.find((family) => family.pattern.test(rawId))?.driver ?? "hanzo";
}

const KNOWN_DRIVERS: Readonly<Record<string, true>> = {
  hanzo: true,
  zoo: true,
  qwen: true,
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

/** The "Local Private AI" group: local on-device models (Hanzo Engine, Ollama, LM Studio, Qwen, Zen). */
function localProvider(
  models: ReadonlyArray<LocalChatModel>,
  skills: ServerProvider["skills"] = [],
  catalogLocalModels: ReadonlyArray<CloudChatModel> = [],
): ServerProvider {
  const catalogItems: ServerProviderModel[] = catalogLocalModels.map((model) => ({
    slug: model.id,
    name: model.label,
    ...(model.provider ? { subProvider: model.provider } : {}),
    isCustom: false,
    isDefault: false,
    capabilities: null,
  }));
  const seenSlugs = new Set(catalogItems.map((m) => m.slug));
  const remoteLocalItems: ServerProviderModel[] = models
    .filter((model) => !seenSlugs.has(model.id) && !seenSlugs.has(localChatSlug(model.id)))
    .map((model) => ({
      slug: localChatSlug(model.id),
      name: model.id === "" ? "Local Zen (Zoo Labs)" : model.id,
      ...(model.engine === undefined ? {} : { subProvider: model.engine }),
      isCustom: false,
      isDefault: false,
      capabilities: null,
    }));
  const combined =
    catalogItems.length > 0 || remoteLocalItems.length > 0
      ? [...catalogItems, ...remoteLocalItems]
      : [
          {
            slug: localChatSlug(""),
            name: "Local Zen (Zoo Labs)",
            isCustom: false,
            isDefault: false,
            capabilities: null,
          },
        ];
  const hasDetectedQwen = combined.some(
    (item) => /qwen/i.test(item.slug) || /qwen/i.test(item.name),
  );
  return {
    instanceId: ProviderInstanceId.make(LOCAL_CHAT_DRIVER),
    driver: ProviderDriverKind.make(LOCAL_CHAT_DRIVER),
    displayName: hasDetectedQwen ? "Devices · Local Private AI (Qwen)" : "Devices · Local Private AI",
    enabled: true,
    installed: true,
    version: null,
    status: "ready",
    auth: { status: "authenticated" },
    checkedAt: CHECKED_AT,
    models: combined,
    slashCommands: [],
    skills,
  };
}

/**
 * Cloud providers from the catalog, plus Zoo Labs and Local Private AI.
 * When `options.unifiedCloud` is set (hero composer), orders tabs as:
 *   Enso (1st, anchored at top) -> Zoo Labs (2nd, Zoo icon) -> Local Private AI (3rd, Qwen/local icon) -> Hanzo Cloud (4th).
 */
export function cloudChatProviders(
  models: ReadonlyArray<CloudChatModel>,
  local?: ReadonlyArray<LocalChatModel>,
  options?: CloudChatProvidersOptions,
): ReadonlyArray<ServerProvider> {
  const skills = options?.skills ?? [];
  if (options?.unifiedCloud) {
    const cloudModels: ServerProviderModel[] = [];
    const zooModels: ServerProviderModel[] = [];
    const catalogLocalModels: CloudChatModel[] = [];
    for (const [index, model] of models.entries()) {
      if (isEnsoFreeModel(model.id, model.label)) continue;
      const driver = cloudChatDriver(model);
      if (driver === LOCAL_CHAT_DRIVER) {
        catalogLocalModels.push(model);
        continue;
      }
      if (driver === "zoo") {
        zooModels.push({
          slug: model.id,
          name: model.label,
          subProvider: model.provider ?? "Zoo Labs",
          isCustom: false,
          isDefault: false,
          capabilities: HANZO_REASONING_CAPABILITIES,
        });
        continue;
      }
      cloudModels.push({
        slug: model.id,
        name: model.label,
        ...(model.provider ? { subProvider: model.provider } : {}),
        isCustom: false,
        isDefault: index === 0,
        capabilities: driver === "hanzo" ? HANZO_REASONING_CAPABILITIES : null,
      });
    }
    const zooProvider: ServerProvider | null =
      zooModels.length > 0
        ? {
            instanceId: ProviderInstanceId.make("zoo"),
            driver: ProviderDriverKind.make("zoo"),
            displayName: "Zoo Labs",
            enabled: true,
            installed: true,
            version: null,
            status: "ready",
            auth: { status: "authenticated" },
            checkedAt: CHECKED_AT,
            models: zooModels,
            slashCommands: [],
            skills,
          }
        : null;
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
    const showLocal =
      options.includeLocal ||
      catalogLocalModels.length > 0 ||
      (local !== undefined && local.length > 0) ||
      local !== undefined;
    const out: ServerProvider[] = [];
    if (zooProvider) out.push(zooProvider);
    if (showLocal) out.push(localProvider(local ?? [], skills, catalogLocalModels));
    out.push(cloudProvider);
    return out;
  }

  const byDriver = new Map<string, ServerProviderModel[]>();
  const owners = new Map<string, string>();
  const catalogLocalModels: CloudChatModel[] = [];
  for (const [index, model] of models.entries()) {
    if (isEnsoFreeModel(model.id, model.label)) continue;
    const driver = cloudChatDriver(model);
    if (driver === LOCAL_CHAT_DRIVER) {
      catalogLocalModels.push(model);
      continue;
    }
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
  const showLocal =
    options?.includeLocal || catalogLocalModels.length > 0 || local !== undefined;
  return showLocal ? [...cloud, localProvider(local ?? [], skills, catalogLocalModels)] : cloud;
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
  const driver =
    options?.unifiedCloud && rawDriver !== LOCAL_CHAT_DRIVER && rawDriver !== "zoo"
      ? "hanzo"
      : rawDriver;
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
