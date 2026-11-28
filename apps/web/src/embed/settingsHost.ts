import { createContext, useContext, type ReactNode } from "react";
import { normalizeSearchText } from "../lib/utils";

export type DevSettingsNavGroup =
  | "Account"
  | "Preferences"
  | "Agents"
  | "Code"
  | "Connections"
  | "More";

/** Product-neutral ownership scope for a host settings section or search item. */
export type DevSettingsScopeKind =
  | "account"
  | "organization"
  | "environment"
  | "project"
  | "device";

export type DevSettingsScopeLabels = Readonly<Partial<Record<DevSettingsScopeKind, string>>>;

export interface DevSettingsNavigateOptions {
  /** Replace the current browser history entry instead of pushing a new one. */
  readonly replace?: boolean;
}

export interface DevSettingsSearchItem {
  /** Unique identifier (also used as the default DOM element `id` for scroll-to-highlight). */
  readonly id: string;
  /** Setting title shown in `/` and `⌘F` settings search results. */
  readonly title: string;
  /** Settings path under `/settings/` containing this setting (host section or built-in route). */
  readonly path: string;
  /** Section label shown beneath the title; defaults to the matching section's label. */
  readonly sectionLabel?: string;
  /** DOM element `id` to scroll into view and pulse-highlight; defaults to `id`. */
  readonly targetId?: string;
  /** Ownership scope badge shown alongside the section label (e.g. Account, Organization). */
  readonly scope?: DevSettingsScopeKind;
  /** Additional keywords matched by `/` and `⌘F` settings search. */
  readonly searchTerms?: readonly string[];
}

export type DevSettingsSectionSearchItem = Omit<DevSettingsSearchItem, "path" | "sectionLabel">;

export interface DevSettingsExtraSection {
  /** Unique path under `/settings/`, e.g. `/settings/billing` or `/settings/account`. */
  readonly path: string;
  /** Sidebar and breadcrumb label. */
  readonly label: string;
  /** Group where the entry appears in the settings sidebar. Defaults to `"Account"`. */
  readonly group?: DevSettingsNavGroup;
  /** Ownership scope for this section (used for search context and scope badges). */
  readonly scope?: DevSettingsScopeKind;
  /** Optional icon rendered in the settings sidebar (`size-4`). */
  readonly icon?: ReactNode;
  /** Additional keywords indexed by the `/` and `⌘F` settings search. */
  readonly searchTerms?: readonly string[];
  /** Individual searchable settings inside this section with scroll-to-highlight targets. */
  readonly searchItems?: readonly DevSettingsSectionSearchItem[];
  /** Panel body rendered when this section is active. */
  readonly render: () => ReactNode;
}

export interface HostSettingsSearchResult {
  readonly kind: "section" | "item";
  readonly id: string;
  readonly title: string;
  readonly path: string;
  readonly targetId: string | null;
  readonly sectionLabel: string;
  readonly group: DevSettingsNavGroup;
  readonly scope: DevSettingsScopeKind | null;
  readonly scopeLabel: string | null;
  readonly icon?: ReactNode;
  readonly isExtraSection: boolean;
}

export interface EmbedSettingsHost {
  /** Render full-bleed inline without the floating AppRouteModal dialog backdrop/portal. */
  readonly inline: boolean;
  /** Called when the user clicks Close (×) or presses Escape. */
  readonly onClose?: () => void;
  /** Host-supplied settings sections (e.g. Account, Billing, Referrals, Integrations, Machines). */
  readonly extraSections: readonly DevSettingsExtraSection[];
  /** Host-supplied searchable settings that live inside built-in Dev slots (e.g. Usage, Providers). */
  readonly extraSearchItems: readonly DevSettingsSearchItem[];
  /** Optional host-specific labels for scopes (e.g. `{ organization: "acme", account: "user@example.com" }`). */
  readonly scopeLabels?: DevSettingsScopeLabels;
  /** Active host-supplied section path, or null when showing a built-in Dev settings route. */
  readonly activeExtraPath: string | null;
  /** Pending DOM element `id` target for scroll-to-highlight inside a host section or slot. */
  readonly activeTargetId: string | null;
  /** Non-null when the host requested an unknown settings path that should show an unavailable notice. */
  readonly unknownPath: string | null;
  /** Select a host-supplied section path, or null when navigating to a built-in Dev route. */
  readonly onSelectExtraPath: (path: string | null, targetId?: string | null) => void;
  /** Clear the active scroll-to-highlight target after scrolling has completed. */
  readonly onTargetHandled?: () => void;
  /** Called whenever navigation selects a built-in or extra settings path. */
  readonly onPathChange?: (nextUrl: string, options?: DevSettingsNavigateOptions) => void;
  /** Optional header rendered at the top of `/settings/usage` (e.g. cloud plan & weekly reset). */
  readonly usageHeader?: ReactNode;
  /** Optional content rendered in the bottom of the settings sidebar (e.g. feedback button). */
  readonly sidebarFooter?: ReactNode;
  /** Optional content rendered on `/settings/providers` for cloud-only or hybrid provider configuration. */
  readonly providersFallback?: ReactNode;
}

const DEFAULT_SCOPE_NAMES: Readonly<Record<DevSettingsScopeKind, string>> = {
  account: "Account",
  organization: "Organization",
  environment: "Environment",
  project: "Project",
  device: "Device",
};

function cleanHostSectionPath(pathname: string): string {
  const raw = pathname.split(/[?#]/)[0] || "/";
  return raw.length > 1 ? raw.replace(/\/+$/, "") : raw;
}

/** Format a human-readable scope badge label for search results and host section headers. */
export function formatDevSettingsScopeLabel(
  scope: DevSettingsScopeKind | null | undefined,
  scopeLabels?: DevSettingsScopeLabels,
): string | null {
  if (!scope) return null;
  const base = DEFAULT_SCOPE_NAMES[scope];
  const detail = scopeLabels?.[scope]?.trim();
  if (!detail || detail.toLowerCase() === base.toLowerCase()) return base;
  return `${base} · ${detail}`;
}

function rankSearchFields(
  normalizedQuery: string,
  queryTokens: readonly string[],
  title: string,
  fields: readonly string[],
): number {
  if (!queryTokens.every((token) => fields.some((field) => field.includes(token)))) return -1;
  const exactPhraseField = fields.findIndex((field) => field.includes(normalizedQuery));
  if (title === normalizedQuery) return 5;
  if (title.startsWith(normalizedQuery)) return 4;
  if (title.includes(normalizedQuery)) return 3;
  if (queryTokens.every((token) => title.includes(token))) return 2;
  if (exactPhraseField >= 0) return 1;
  return 0;
}

/**
 * Search host-supplied settings sections and individual host setting items.
 * Returns ranked results with section label, scope context, and scroll-to-highlight target IDs.
 */
export function searchHostSettings(
  query: string,
  extraSections: readonly DevSettingsExtraSection[],
  extraSearchItems: readonly DevSettingsSearchItem[] = [],
  scopeLabels?: DevSettingsScopeLabels,
): ReadonlyArray<HostSettingsSearchResult> {
  const normalizedQuery = normalizeSearchText(query);
  if (normalizedQuery.length === 0) return [];
  const queryTokens = normalizedQuery.split(" ");

  const sectionByPath = new Map<string, DevSettingsExtraSection>();
  for (const section of extraSections) {
    sectionByPath.set(cleanHostSectionPath(section.path), section);
  }

  const scored: Array<{
    readonly result: HostSettingsSearchResult;
    readonly rank: number;
    readonly order: number;
  }> = [];
  const seen = new Set<string>();
  let order = 0;

  const pushCandidate = (
    result: HostSettingsSearchResult,
    fields: readonly string[],
  ) => {
    const dedupeKey = `${result.path}#${result.targetId ?? ""}:${result.kind}`;
    if (seen.has(dedupeKey)) return;
    const title = normalizeSearchText(result.title);
    const rank = rankSearchFields(normalizedQuery, queryTokens, title, fields);
    if (rank < 0) return;
    seen.add(dedupeKey);
    scored.push({ result, rank, order: order++ });
  };

  for (const section of extraSections) {
    const path = cleanHostSectionPath(section.path);
    const group = section.group ?? "Account";
    const sectionScope = section.scope ?? null;
    const sectionScopeLabel = formatDevSettingsScopeLabel(sectionScope, scopeLabels);

    // Individual setting items inside this host section rank alongside Dev's setting rows.
    for (const item of section.searchItems ?? []) {
      const itemScope = item.scope ?? sectionScope;
      const itemScopeLabel = formatDevSettingsScopeLabel(itemScope, scopeLabels);
      const targetId = item.targetId ?? item.id;
      pushCandidate(
        {
          kind: "item",
          id: item.id,
          title: item.title,
          path,
          targetId,
          sectionLabel: section.label,
          group,
          scope: itemScope,
          scopeLabel: itemScopeLabel,
          ...(section.icon !== undefined ? { icon: section.icon } : {}),
          isExtraSection: true,
        },
        [
          normalizeSearchText(item.title),
          normalizeSearchText(section.label),
          normalizeSearchText(group),
          ...(itemScopeLabel ? [normalizeSearchText(itemScopeLabel)] : []),
          ...(item.searchTerms ?? []).map(normalizeSearchText),
        ],
      );
    }

    // Section-level result remains searchable by its own name and keywords.
    pushCandidate(
      {
        kind: "section",
        id: path,
        title: section.label,
        path,
        targetId: null,
        sectionLabel: group,
        group,
        scope: sectionScope,
        scopeLabel: sectionScopeLabel,
        ...(section.icon !== undefined ? { icon: section.icon } : {}),
        isExtraSection: true,
      },
      [
        normalizeSearchText(section.label),
        normalizeSearchText(group),
        ...(sectionScopeLabel ? [normalizeSearchText(sectionScopeLabel)] : []),
        ...(section.searchTerms ?? []).map(normalizeSearchText),
      ],
    );
  }

  // Host items hosted inside built-in Dev sections (e.g. Usage reset, Cloud Default model).
  for (const item of extraSearchItems) {
    const path = cleanHostSectionPath(item.path);
    const matchedSection = sectionByPath.get(path);
    const isExtraSection = matchedSection !== undefined;
    const group = matchedSection?.group ?? "Account";
    const sectionLabel = item.sectionLabel ?? matchedSection?.label ?? group;
    const scope = item.scope ?? matchedSection?.scope ?? null;
    const scopeLabel = formatDevSettingsScopeLabel(scope, scopeLabels);
    const targetId = item.targetId ?? item.id;
    pushCandidate(
      {
        kind: "item",
        id: item.id,
        title: item.title,
        path,
        targetId,
        sectionLabel,
        group,
        scope,
        scopeLabel,
        ...(matchedSection?.icon !== undefined ? { icon: matchedSection.icon } : {}),
        isExtraSection,
      },
      [
        normalizeSearchText(item.title),
        normalizeSearchText(sectionLabel),
        ...(scopeLabel ? [normalizeSearchText(scopeLabel)] : []),
        ...(item.searchTerms ?? []).map(normalizeSearchText),
      ],
    );
  }

  return scored
    .toSorted(
      (left, right) =>
        right.rank - left.rank ||
        (left.result.kind === right.result.kind ? 0 : left.result.kind === "item" ? -1 : 1) ||
        left.order - right.order,
    )
    .map(({ result }) => result);
}

export const EmbedSettingsHostContext = createContext<EmbedSettingsHost | null>(null);

export function useEmbedSettingsHost(): EmbedSettingsHost | null {
  return useContext(EmbedSettingsHostContext);
}
