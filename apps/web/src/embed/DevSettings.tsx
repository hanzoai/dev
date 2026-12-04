import "./embedded";
import { RouterProvider } from "@tanstack/react-router";
import { useEffect, useEffectEvent, useRef, useState, type ReactNode } from "react";

import { ensureClientAppearance } from "../appInit";
import { movedSettingsPath } from "../components/settings/settingsSearch";
import { I18nProvider } from "../i18n/I18nProvider";
import { whenLocaleReady } from "../i18n/runtime";
import { AppAtomRegistryProvider } from "../rpc/atomRegistry";
import { createSlot, EmbedContext, useEmbed, type EmbedState } from "./context";
import { ensureEmbeddedRouter } from "./DevProvider";
import {
  EmbedSettingsHostContext,
  searchHostSettings,
  formatDevSettingsScopeLabel,
  type DevSettingsExtraSection,
  type DevSettingsNavGroup,
  type DevSettingsNavigateOptions,
  type DevSettingsScopeKind,
  type DevSettingsScopeLabels,
  type DevSettingsSearchItem,
  type DevSettingsSectionSearchItem,
  type EmbedSettingsHost,
  type HostSettingsSearchResult,
} from "./settingsHost";

export { searchHostSettings, formatDevSettingsScopeLabel };
export type {
  DevSettingsExtraSection,
  DevSettingsNavGroup,
  DevSettingsNavigateOptions,
  DevSettingsScopeKind,
  DevSettingsScopeLabels,
  DevSettingsSearchItem,
  DevSettingsSectionSearchItem,
  HostSettingsSearchResult,
};

/** Built-in Hanzo Dev settings paths rendered natively by `<DevSettings>`. */
export const DEV_SETTINGS_PATHS: ReadonlySet<string> = new Set([
  "/settings/general",
  "/settings/appearance",
  "/settings/chat",
  "/settings/diffs",
  "/settings/keybindings",
  "/settings/voice",
  "/settings/snap-shot",
  "/settings/providers",
  "/settings/usage",
  "/settings/threads",
  "/settings/browser",
  "/settings/devices",
  "/settings/scheduled-tasks",
  "/settings/projects",
  "/settings/source-control",
  "/settings/worktrees",
  "/settings/connections",
  "/settings/hanzo",
  "/settings/access",
  "/settings/secrets",
  "/settings/maintenance",
  "/settings/labs",
  "/settings/about",
  "/settings/archived",
  "/settings/diagnostics",
  "/settings/open-source-licenses",
]);

/**
 * Intentional redirects from legacy/renamed Hanzo Dev settings routes to their canonical homes.
 * Mirrors `RENAMED_SETTINGS_PATHS` in `settingsSearch.ts` and `_chat.settings.{storage,integrations,beta}.tsx`.
 */
export const DEV_SETTINGS_REDIRECTS: Readonly<Record<string, string>> = {
  "/settings/storage": "/settings/maintenance",
  "/settings/beta": "/settings/labs",
  "/settings/integrations": "/settings/browser",
};

const SETTINGS_SCOPE_QUERY_KEYS = [
  "project",
  "machine",
  "checkout",
  "environmentId",
  "instanceId",
] as const;

export interface ParsedDevSettingsLocation {
  readonly pathname: string;
  readonly search: string;
  readonly hash: string;
}

export type DevSettingsPathResolution =
  | { readonly kind: "builtin"; readonly path: string; readonly redirectedFrom?: string }
  | { readonly kind: "extra"; readonly path: string; readonly redirectedFrom?: string }
  | { readonly kind: "unknown"; readonly path: string };

function cleanSettingsPath(pathname: string): string {
  const raw = pathname.split(/[?#]/)[0] || "/settings/general";
  return raw.length > 1 ? raw.replace(/\/+$/, "") : raw;
}

function normalizeSearchString(search: string | undefined): string {
  if (!search) return "";
  const trimmed = search.trim();
  if (!trimmed || trimmed === "?") return "";
  return trimmed.startsWith("?") ? trimmed : `?${trimmed}`;
}

function normalizeHashString(hash: string | undefined): string {
  if (!hash) return "";
  const trimmed = hash.trim();
  if (!trimmed || trimmed === "#") return "";
  return trimmed.startsWith("#") ? trimmed : `#${trimmed}`;
}

/** Parse a host URL or pathname (+ optional search/hash overrides) into normalized parts. */
export function parseDevSettingsLocation(
  pathname = "/settings/general",
  search?: string,
  hash?: string,
): ParsedDevSettingsLocation {
  const hashIdx = pathname.indexOf("#");
  const withoutHash = hashIdx >= 0 ? pathname.slice(0, hashIdx) : pathname;
  const inlineHash = hashIdx >= 0 ? pathname.slice(hashIdx) : "";
  const qIdx = withoutHash.indexOf("?");
  const rawPath = qIdx >= 0 ? withoutHash.slice(0, qIdx) : withoutHash;
  const inlineSearch = qIdx >= 0 ? withoutHash.slice(qIdx) : "";

  return {
    pathname: cleanSettingsPath(rawPath),
    search: normalizeSearchString(search !== undefined ? search : inlineSearch),
    hash: normalizeHashString(hash !== undefined ? hash : inlineHash),
  };
}

/** True when `pathname` is a known built-in Hanzo Dev settings route. */
export function isDevSettingsPath(pathname: string): boolean {
  return DEV_SETTINGS_PATHS.has(cleanSettingsPath(pathname));
}

/**
 * Resolve a host settings pathname into a canonical built-in route, host extra section,
 * intentional legacy redirect, or an explicit `unknown` state (never silently masking unknown panels).
 */
export function resolveDevSettingsPath(
  pathname: string,
  extraPaths?: ReadonlySet<string>,
  hash = "",
): DevSettingsPathResolution {
  const clean = cleanSettingsPath(pathname);
  const cleanHash = hash.replace(/^#/, "");

  if (clean === "/settings") {
    return { kind: "builtin", path: "/settings/general", redirectedFrom: clean };
  }
  if (extraPaths?.has(clean)) {
    return { kind: "extra", path: clean };
  }
  if (DEV_SETTINGS_PATHS.has(clean)) {
    const moved = cleanHash ? movedSettingsPath(clean, cleanHash) : null;
    if (moved && moved !== clean) {
      return { kind: "builtin", path: moved, redirectedFrom: clean };
    }
    return { kind: "builtin", path: clean };
  }

  const moved = movedSettingsPath(clean, cleanHash);
  if (moved) {
    if (extraPaths?.has(moved)) {
      return { kind: "extra", path: moved, redirectedFrom: clean };
    }
    return { kind: "builtin", path: moved, redirectedFrom: clean };
  }

  const redirected = DEV_SETTINGS_REDIRECTS[clean];
  if (redirected) {
    if (extraPaths?.has(redirected)) {
      return { kind: "extra", path: redirected, redirectedFrom: clean };
    }
    return { kind: "builtin", path: redirected, redirectedFrom: clean };
  }

  return { kind: "unknown", path: clean };
}

/** Resolve a host settings pathname to a canonical built-in Dev path or extra-section path. */
export function normalizeDevSettingsPath(
  pathname: string,
  extraPaths?: ReadonlySet<string>,
): string {
  const parsed = parseDevSettingsLocation(pathname);
  const resolved = resolveDevSettingsPath(parsed.pathname, extraPaths, parsed.hash);
  return resolved.kind === "unknown" ? "/settings/general" : resolved.path;
}

function parseSearchRecord(search: string): Record<string, string> {
  const params = new URLSearchParams(search.startsWith("?") ? search.slice(1) : search);
  const out: Record<string, string> = {};
  for (const [key, value] of params.entries()) {
    if (value.length > 0) out[key] = value;
  }
  return out;
}

/**
 * Combine a settings pathname with preserved host query parameters, updated scope parameters,
 * and optional hash anchor into a canonical host URL string.
 */
export function buildDevSettingsHostUrl(
  nextPathname: string,
  options: {
    readonly currentSearch?: string;
    readonly scopeSearch?: Readonly<Record<string, unknown>>;
    readonly hash?: string;
  } = {},
): string {
  const parsed = parseDevSettingsLocation(nextPathname);
  const params = new URLSearchParams((options.currentSearch ?? "").replace(/^\?/, ""));

  // Merge inline search params from `nextPathname` if present.
  if (parsed.search) {
    for (const [key, value] of new URLSearchParams(parsed.search.slice(1)).entries()) {
      params.set(key, value);
    }
  }

  // When explicit scopeSearch is provided (from internal router updates), replace scope keys
  // while keeping non-scope host query params (such as `org`) intact.
  if (options.scopeSearch !== undefined) {
    for (const key of SETTINGS_SCOPE_QUERY_KEYS) {
      params.delete(key);
      const val = options.scopeSearch[key];
      if (typeof val === "string" && val.trim().length > 0) {
        params.set(key, val);
      }
    }
  }

  const qs = params.toString();
  const nextHash = normalizeHashString(options.hash !== undefined ? options.hash : parsed.hash);
  return `${parsed.pathname}${qs ? `?${qs}` : ""}${nextHash}`;
}

export interface DevSettingsProps {
  /** Active host URL pathname (may also include `?search#hash`). */
  readonly pathname?: string;
  /** Active host URL query string (e.g. `"?project=foo&machine=env-1&org=acme"`). */
  readonly search?: string;
  /** Active host URL hash anchor (e.g. `"#default-model"`). */
  readonly hash?: string;
  /** Called when the user selects a settings section, changes scope, or jumps via search. */
  readonly onNavigate?: (pathname: string, options?: DevSettingsNavigateOptions) => void;
  /** Called when the user clicks the top-right Close (×) button or presses Escape. */
  readonly onClose?: () => void;
  /** Additional host-owned settings sections (e.g. Account, Billing, Referrals, Integrations). */
  readonly extraSections?: readonly DevSettingsExtraSection[];
  /** Additional host-owned searchable settings rendered inside built-in Dev slots (Usage, Providers). */
  readonly extraSearchItems?: readonly DevSettingsSearchItem[];
  /** Optional labels for product/workspace scopes (e.g. `{ organization: "acme" }`). */
  readonly scopeLabels?: DevSettingsScopeLabels;
  /** Optional content rendered at the top of `/settings/usage` (e.g. cloud plan meter & weekly reset). */
  readonly usageHeader?: ReactNode;
  /** Optional content rendered in the settings sidebar footer (e.g. feedback button). */
  readonly sidebarFooter?: ReactNode;
  /** Optional fallback/cloud content rendered on `/settings/providers`. */
  readonly providersFallback?: ReactNode;
  /** Additional className applied to the full-size settings root. */
  readonly className?: string;
}

/**
 * Hanzo Dev's canonical inline Settings surface for host apps (`hanzo.app`, Desktop, Studio, IDE, Team, Bot).
 * Reuses Dev's real Settings routes, search, scope picker, and Theme Editor with product-neutral host slots.
 */
export function DevSettings({
  pathname = "/settings/general",
  search,
  hash,
  onNavigate,
  onClose,
  extraSections = [],
  extraSearchItems = [],
  scopeLabels,
  usageHeader,
  sidebarFooter,
  providersFallback,
  className,
}: DevSettingsProps): ReactNode {
  const parentEmbed = useEmbed();
  const parsed = parseDevSettingsLocation(pathname, search, hash);
  const extraPaths = new Set(extraSections.map((section) => cleanSettingsPath(section.path)));
  const resolution = resolveDevSettingsPath(parsed.pathname, extraPaths, parsed.hash);
  const derivedExtra = resolution.kind === "extra" ? resolution.path : null;
  const unknownPath = resolution.kind === "unknown" ? resolution.path : null;
  const currentHostUrl = `${parsed.pathname}${parsed.search}${parsed.hash}`;

  const [extraSelection, setExtraSelection] = useState<{
    readonly forUrl: string;
    readonly value: string | null;
  }>(() => ({ forUrl: currentHostUrl, value: derivedExtra }));
  const activeExtraPath =
    extraSelection.forUrl === currentHostUrl ? extraSelection.value : derivedExtra;

  const derivedTargetId = parsed.hash ? parsed.hash.replace(/^#/, "") : null;
  const [pendingTarget, setPendingTarget] = useState<{
    readonly forUrl: string;
    readonly value: string | null;
  }>(() => ({ forUrl: currentHostUrl, value: derivedTargetId }));
  const activeTargetId =
    pendingTarget.forUrl === currentHostUrl ? pendingTarget.value : derivedTargetId;

  const [ready, setReady] = useState(false);

  const router = parentEmbed?.router ?? ensureEmbeddedRouter();
  const [ownSlots] = useState(() => ({ threads: createSlot(), workspace: createSlot() }));
  const embedState: EmbedState = parentEmbed ?? {
    runtime: null,
    router,
    slots: ownSlots,
  };

  // Deduplication & loop-prevention refs between host history and Dev's internal memory router.
  const syncingFromHostRef = useRef(false);
  const lastEmittedUrlRef = useRef(currentHostUrl);
  // oxlint-disable-next-line hanzo/no-unreasoned-state-sync -- keeps deduplication ref aligned with host URL updates including browser Back/Forward
  useEffect(() => {
    lastEmittedUrlRef.current = currentHostUrl;
  }, [currentHostUrl]);

  const emitHostNavigate = useEffectEvent(
    (nextUrl: string, options?: DevSettingsNavigateOptions) => {
      if (nextUrl === currentHostUrl || nextUrl === lastEmittedUrlRef.current) return;
      lastEmittedUrlRef.current = nextUrl;
      onNavigate?.(nextUrl, options);
    },
  );

  // oxlint-disable-next-line hanzo/no-unreasoned-state-sync -- activates client appearance vars, loads the shared router, and waits for i18n locale catalogs once
  useEffect(() => {
    ensureClientAppearance();
    let live = true;
    void router
      .load()
      .then(whenLocaleReady)
      .then(() => {
        if (live) setReady(true);
      });
    return () => {
      live = false;
    };
  }, [router]);

  // Canonicalize intentional legacy redirects (e.g. /settings, /settings/storage, /settings/beta)
  // via `replace: true` so browser Back never traps the user in a redirect loop.
  // oxlint-disable-next-line hanzo/no-unreasoned-state-sync -- updates the host URL once when a legacy alias redirects
  useEffect(() => {
    if (resolution.kind === "unknown" || !resolution.redirectedFrom) return;
    const canonicalUrl = buildDevSettingsHostUrl(resolution.path, {
      currentSearch: parsed.search,
      hash: parsed.hash,
    });
    emitHostNavigate(canonicalUrl, { replace: true });
  }, [resolution, parsed.search, parsed.hash]);

  const routerTarget = resolution.kind === "builtin" ? resolution.path : "/settings/general";
  const routerSearchObj = parseSearchRecord(parsed.search);
  const routerHash = resolution.kind === "builtin" ? parsed.hash.replace(/^#/, "") : "";

  // oxlint-disable-next-line hanzo/no-unreasoned-state-sync -- synchronizes the internal memory-history router to the host URL (pathname + scope query + hash)
  useEffect(() => {
    const loc = router.history.location;
    const currentPath = cleanSettingsPath(loc.pathname);
    const currentSearch = normalizeSearchString(loc.search);
    const currentHash = (loc.hash || "").replace(/^#/, "");
    const targetSearch =
      buildDevSettingsHostUrl(routerTarget, {
        scopeSearch: routerSearchObj,
      }).split("?")[1] ?? "";
    const normalizedTargetSearch = normalizeSearchString(targetSearch);

    if (
      currentPath === routerTarget &&
      currentSearch === normalizedTargetSearch &&
      currentHash === routerHash
    ) {
      return;
    }

    syncingFromHostRef.current = true;
    void Promise.resolve(
      router.navigate({
        to: routerTarget as "/settings/general",
        search: routerSearchObj as never,
        hash: routerHash,
        replace: true,
        hashScrollIntoView: false,
      }),
    ).finally(() => {
      syncingFromHostRef.current = false;
    });
  }, [router, routerTarget, routerSearchObj, routerHash]);

  const onHistoryChange = useEffectEvent(() => {
    if (syncingFromHostRef.current) return;
    if (activeExtraPath !== null || unknownPath !== null) return;
    const loc = router.history.location;
    const currentPath = cleanSettingsPath(loc.pathname);
    if (!currentPath.startsWith("/settings/")) return;

    const currentScopeSearch = parseSearchRecord(loc.search);
    const currentHash = normalizeHashString(loc.hash);
    const nextUrl = buildDevSettingsHostUrl(currentPath, {
      currentSearch: parsed.search,
      scopeSearch: currentScopeSearch,
      hash: currentHash,
    });

    if (nextUrl === lastEmittedUrlRef.current) return;

    // Clearing a one-shot search highlight hash on the same page should replace, not push history.
    const samePageHashClear =
      currentPath === parsed.pathname &&
      currentHash === "" &&
      parsed.hash !== "" &&
      nextUrl ===
        buildDevSettingsHostUrl(parsed.pathname, {
          currentSearch: parsed.search,
          scopeSearch: currentScopeSearch,
          hash: "",
        });
    emitHostNavigate(nextUrl, samePageHashClear ? { replace: true } : undefined);
  });

  // oxlint-disable-next-line hanzo/no-unreasoned-state-sync -- forwards internal TanStack Router transitions (links, scope changes, search jumps) back to the host URL
  useEffect(() => router.history.subscribe(onHistoryChange), [router]);

  const handleSelectExtraPath = (nextPath: string | null, nextTargetId: string | null = null) => {
    setExtraSelection({
      forUrl: currentHostUrl,
      value: nextPath ? cleanSettingsPath(nextPath) : null,
    });
    setPendingTarget({
      forUrl: currentHostUrl,
      value: nextTargetId ? nextTargetId.replace(/^#/, "") : null,
    });
  };

  const handleTargetHandled = () => {
    setPendingTarget({ forUrl: currentHostUrl, value: null });
    if (parsed.hash) {
      const cleanedUrl = buildDevSettingsHostUrl(
        activeExtraPath ?? (resolution.kind === "builtin" ? resolution.path : parsed.pathname),
        { currentSearch: parsed.search, hash: "" },
      );
      emitHostNavigate(cleanedUrl, { replace: true });
    }
  };

  const handlePathChange = (nextUrl: string, options?: DevSettingsNavigateOptions) => {
    const target = parseDevSettingsLocation(nextUrl);
    const mergedUrl = buildDevSettingsHostUrl(target.pathname, {
      currentSearch: target.search || parsed.search,
      hash: target.hash,
    });
    emitHostNavigate(mergedUrl, options);
  };

  const settingsHost: EmbedSettingsHost = {
    inline: true,
    ...(onClose ? { onClose } : {}),
    extraSections,
    extraSearchItems,
    ...(scopeLabels ? { scopeLabels } : {}),
    activeExtraPath,
    activeTargetId,
    unknownPath,
    onSelectExtraPath: handleSelectExtraPath,
    onTargetHandled: handleTargetHandled,
    onPathChange: handlePathChange,
    ...(usageHeader !== undefined ? { usageHeader } : {}),
    ...(sidebarFooter !== undefined ? { sidebarFooter } : {}),
    ...(providersFallback !== undefined ? { providersFallback } : {}),
  };

  const attachWorkspace = (el: HTMLDivElement | null) => {
    embedState.slots.workspace.set(el);
  };

  const content = (
    <EmbedSettingsHostContext.Provider value={settingsHost}>
      <div
        data-dev-settings-root=""
        className={className}
        style={{
          display: "flex",
          flex: 1,
          width: "100%",
          height: "100%",
          minWidth: 0,
          minHeight: 0,
          position: "relative",
        }}
      >
        {!parentEmbed && ready ? <RouterProvider router={router} /> : null}
        <div
          ref={attachWorkspace}
          style={{
            display: "flex",
            flex: 1,
            width: "100%",
            height: "100%",
            minWidth: 0,
            minHeight: 0,
          }}
        />
      </div>
    </EmbedSettingsHostContext.Provider>
  );

  if (parentEmbed) return content;

  return (
    <EmbedContext.Provider value={embedState}>
      <I18nProvider>
        <AppAtomRegistryProvider>{content}</AppAtomRegistryProvider>
      </I18nProvider>
    </EmbedContext.Provider>
  );
}
