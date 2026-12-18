import type { ServerProvider, ServerProviderModel } from "@hanzo/dev-contracts";
import {
  HANZO_REASONING_CAPABILITIES,
  isEnsoFreeModel,
  withHanzoReasoningCapabilities,
} from "@hanzo/dev-shared/model";
import type { SharedIdentitySnapshot } from "@hanzo/dev-shared/hanzoSharedIdentity";
import * as HostProcess from "@hanzo/dev-shared/HostProcess";
import { resolveCommandPath } from "@hanzo/dev-shared/shell";
import * as Effect from "effect/Effect";
import * as FileSystem from "effect/FileSystem";
import * as Path from "effect/Path";

import { readSharedIdentity, type SharedIdentityHost } from "./hanzoSharedIdentityNode.ts";

export const CURATED_HANZO_MODELS: ReadonlyArray<ServerProviderModel> = [
  {
    slug: "enso-auto",
    name: "Enso (Auto Router)",
    shortName: "Enso",
    isCustom: false,
    isDefault: true,
    aliases: ["enso"],
    capabilities: HANZO_REASONING_CAPABILITIES,
  },
  {
    slug: "enso-ultra",
    name: "Enso Ultra",
    shortName: "Ultra",
    isCustom: false,
    capabilities: HANZO_REASONING_CAPABILITIES,
  },
  {
    slug: "enso-max",
    name: "Enso Max",
    shortName: "Max",
    isCustom: false,
    capabilities: HANZO_REASONING_CAPABILITIES,
  },
  {
    slug: "enso-pro",
    name: "Enso Pro",
    shortName: "Pro",
    isCustom: false,
    capabilities: HANZO_REASONING_CAPABILITIES,
  },
  {
    slug: "zen6-coder",
    name: "Zen 6 Coder",
    shortName: "Zen 6 Coder",
    isCustom: false,
    aliases: ["zen", "zen-coder"],
    capabilities: HANZO_REASONING_CAPABILITIES,
  },
  {
    slug: "zen6-max",
    name: "Zen 6 Max",
    shortName: "Zen 6 Max",
    isCustom: false,
    capabilities: HANZO_REASONING_CAPABILITIES,
  },
  {
    slug: "zen6",
    name: "Zen 6",
    shortName: "Zen 6",
    isCustom: false,
    capabilities: HANZO_REASONING_CAPABILITIES,
  },
  {
    slug: "zen6-flash",
    name: "Zen 6 Flash",
    shortName: "Zen 6 Flash",
    isCustom: false,
    capabilities: HANZO_REASONING_CAPABILITIES,
  },
  {
    slug: "hanzo/kai",
    name: "Kai 1.7",
    shortName: "Kai",
    isCustom: false,
    aliases: ["kai"],
    capabilities: HANZO_REASONING_CAPABILITIES,
  },
  {
    slug: "enso-flash",
    name: "Enso Flash",
    shortName: "Flash",
    isCustom: false,
    capabilities: HANZO_REASONING_CAPABILITIES,
  },
];

export type LocalHanzoIdentitySnapshot = SharedIdentitySnapshot;
export const sharedIdentityHost = Effect.fn("hanzoLocalIdentity.sharedIdentityHost")(function* () {
  return {
    platform: yield* HostProcess.Platform,
    home: yield* HostProcess.HomeDirectory,
    env: yield* HostProcess.Environment,
  } satisfies SharedIdentityHost;
});

export const readLocalHanzoIdentities = Effect.fn("hanzoLocalIdentity.readLocalHanzoIdentities")(
  function* () {
    const host = yield* sharedIdentityHost();
    return yield* Effect.promise(() => readSharedIdentity(host));
  },
);

export const resolveHanzoProviderAuth = Effect.fn("hanzoLocalIdentity.resolveHanzoProviderAuth")(
  function* () {
    const snapshot = yield* readLocalHanzoIdentities();
    const active = snapshot.accounts.find((entry) => entry.id === snapshot.activeAccountId);
    if (!active) {
      return {
        status: "unknown",
        type: "hanzo",
        label: "Hanzo Cloud",
      } satisfies ServerProvider["auth"];
    }
    const extraCount = Math.max(0, snapshot.accounts.length - 1);
    const label =
      extraCount > 0 ? `Hanzo IAM (${active.id} +${extraCount})` : `Hanzo IAM (${active.id})`;
    return {
      status: "authenticated",
      type: "hanzo",
      label,
      ...(active.email ? { email: active.email } : {}),
      workspaceId: active.owner,
    } satisfies ServerProvider["auth"];
  },
);

export const mergeCuratedHanzoModels = (
  discovered: ReadonlyArray<ServerProviderModel> | undefined,
): ReadonlyArray<ServerProviderModel> => {
  const bySlug = new Map<string, ServerProviderModel>();
  const usedNames = new Set<string>();
  const canonicalSlug = (slug: string) =>
    slug
      .trim()
      .toLowerCase()
      .replace(/^hanzo\//, "");
  const canonicalCuratedSlugs = new Set<string>();
  for (const curated of CURATED_HANZO_MODELS) {
    bySlug.set(curated.slug, curated);
    canonicalCuratedSlugs.add(canonicalSlug(curated.slug));
    usedNames.add(curated.name.trim().toLowerCase());
  }
  for (const model of discovered ?? []) {
    if (isEnsoFreeModel(model.slug, model.name)) continue;
    if (bySlug.has(model.slug) || canonicalCuratedSlugs.has(canonicalSlug(model.slug))) continue;
    const normalizedName = model.name.trim().toLowerCase();
    const disambiguatedName = usedNames.has(normalizedName)
      ? `${model.name} (${model.slug})`
      : model.name;
    usedNames.add(disambiguatedName.trim().toLowerCase());
    bySlug.set(model.slug, {
      ...model,
      name: disambiguatedName,
      isDefault: false,
      capabilities: withHanzoReasoningCapabilities(model.capabilities),
    });
  }
  return Array.from(bySlug.values());
};

const isScriptShimPath = (resolvedPath: string): boolean => /\.(?:m|c)?js$/iu.test(resolvedPath);

const existingNativeCandidate = Effect.fn("hanzoLocalIdentity.existingNativeCandidate")(function* (
  candidates: ReadonlyArray<string>,
) {
  const fs = yield* FileSystem.FileSystem;
  for (const candidate of candidates) {
    if (yield* fs.exists(candidate).pipe(Effect.orElseSucceed(() => false))) {
      const resolved = yield* fs.realPath(candidate).pipe(Effect.orElseSucceed(() => candidate));
      if (isScriptShimPath(resolved)) {
        continue;
      }
      return candidate;
    }
  }
  return null;
});

export const resolveDefaultHanzoGenBinary = Effect.fn(
  "hanzoLocalIdentity.resolveDefaultHanzoGenBinary",
)(function* () {
  const path = yield* Path.Path;
  const home = yield* HostProcess.HomeDirectory;
  const platform = yield* HostProcess.Platform;
  const env = yield* HostProcess.Environment;
  const exe = platform === "win32" ? ".exe" : "";
  const candidates = [
    path.join(home, ".local", "bin", `gen${exe}`),
    path.join(home, ".local", "bin", `hanzo-gen${exe}`),
    path.join(home, ".hanzo", "bin", `gen${exe}`),
    path.join(home, ".hanzo", "bin", `hanzo-gen${exe}`),
    ...(platform === "win32"
      ? []
      : [
          "/opt/homebrew/bin/gen",
          "/opt/homebrew/bin/hanzo-gen",
          "/usr/local/bin/gen",
          "/usr/local/bin/hanzo-gen",
        ]),
  ];
  const fromKnown = yield* existingNativeCandidate(candidates);
  if (fromKnown) return fromKnown;
  for (const command of ["gen", "hanzo-gen"]) {
    const resolved = yield* resolveCommandPath(command, { env }).pipe(
      Effect.orElseSucceed(() => null),
    );
    if (resolved) {
      return resolved;
    }
  }
  return null;
});

const resolveDefaultHanzoBinary = Effect.fn("hanzoLocalIdentity.resolveDefaultHanzoBinary")(
  function* () {
    const path = yield* Path.Path;
    const home = yield* HostProcess.HomeDirectory;
    const platform = yield* HostProcess.Platform;
    const exe = platform === "win32" ? ".exe" : "";
    const candidates = [
      path.join(home, ".local", "bin", `hanzo${exe}`),
      path.join(home, ".hanzo", "bin", `hanzo${exe}`),
      ...(platform === "win32" ? [] : ["/opt/homebrew/bin/hanzo", "/usr/local/bin/hanzo"]),
    ];
    return (yield* existingNativeCandidate(candidates)) ?? "hanzo";
  },
);

interface ResolvedNativeHanzoGenRuntime {
  readonly appServerBinary: string;
  readonly genBinary: string | null;
  readonly hanzoCliBinary: string | null;
}

const DEFAULT_HANZO_BINARY_NAMES = new Set([
  "",
  "hanzo",
  "hanzo.exe",
  "gen",
  "gen.exe",
  "hanzo-gen",
  "hanzo-gen.exe",
  "dev",
  "dev.exe",
  "hanzo-dev",
  "hanzo-dev.exe",
]);

/**
 * Resolves the native `gen` (`hanzo-gen`) runtime for HanzoDriver and HanzoGenDriver.
 * Prefers standalone `gen` (`["app-server"]`) and falls back to `hanzo` CLI (`["gen", "app-server"]`)
 * when `gen` is not installed standalone on PATH.
 */
export const resolveNativeHanzoGenRuntime = Effect.fn(
  "hanzoLocalIdentity.resolveNativeHanzoGenRuntime",
)(function* (configuredBinaryPath?: string) {
  const path = yield* Path.Path;
  const platform = yield* HostProcess.Platform;
  const exe = platform === "win32" ? ".exe" : "";
  const configured = configuredBinaryPath?.trim() ?? "";
  const hasPathSeparator = configured.includes("/") || configured.includes("\\");
  const baseName = configured.replace(/\\/g, "/").split("/").pop()?.toLowerCase() ?? "";

  if (configured && !DEFAULT_HANZO_BINARY_NAMES.has(baseName)) {
    return {
      appServerBinary: configured,
      genBinary: null,
      hanzoCliBinary: null,
    } satisfies ResolvedNativeHanzoGenRuntime;
  }

  if (
    hasPathSeparator &&
    (baseName === "gen" ||
      baseName === "gen.exe" ||
      baseName === "hanzo-gen" ||
      baseName === "hanzo-gen.exe")
  ) {
    const hanzoCliBinary = yield* resolveDefaultHanzoBinary();
    return {
      appServerBinary: configured,
      genBinary: configured,
      hanzoCliBinary,
    } satisfies ResolvedNativeHanzoGenRuntime;
  }

  if (hasPathSeparator && (baseName === "hanzo" || baseName === "hanzo.exe")) {
    const dir = path.dirname(configured);
    const siblingGen = yield* existingNativeCandidate([
      path.join(dir, `gen${exe}`),
      path.join(dir, `hanzo-gen${exe}`),
    ]);
    if (siblingGen) {
      return {
        appServerBinary: siblingGen,
        genBinary: siblingGen,
        hanzoCliBinary: configured,
      } satisfies ResolvedNativeHanzoGenRuntime;
    }
    return {
      appServerBinary: configured,
      genBinary: null,
      hanzoCliBinary: configured,
    } satisfies ResolvedNativeHanzoGenRuntime;
  }

  const hanzoCliBinary = yield* resolveDefaultHanzoBinary();
  const genBinary = yield* resolveDefaultHanzoGenBinary();
  if (genBinary) {
    return {
      appServerBinary: genBinary,
      genBinary,
      hanzoCliBinary,
    } satisfies ResolvedNativeHanzoGenRuntime;
  }

  if (hanzoCliBinary.includes("/") || hanzoCliBinary.includes("\\")) {
    const dir = path.dirname(hanzoCliBinary);
    const siblingGen = yield* existingNativeCandidate([
      path.join(dir, `gen${exe}`),
      path.join(dir, `hanzo-gen${exe}`),
    ]);
    if (siblingGen) {
      return {
        appServerBinary: siblingGen,
        genBinary: siblingGen,
        hanzoCliBinary,
      } satisfies ResolvedNativeHanzoGenRuntime;
    }
  }

  return {
    appServerBinary: hanzoCliBinary,
    genBinary: null,
    hanzoCliBinary,
  } satisfies ResolvedNativeHanzoGenRuntime;
});
