import type { ServerProviderSkill } from "@hanzo/dev-contracts";
import { useEffect, useState } from "react";

const HANZO_SKILLS_INDEX_URL = "https://hanzoskills.com/search.json";
const HANZO_SKILLS_CACHE_KEY = "hanzo.skills.catalog.v1";
const CACHE_TTL_MS = 6 * 60 * 60 * 1000;

interface CompactSkillEntry {
  readonly i?: unknown;
  readonly id?: unknown;
  readonly name?: unknown;
  readonly c?: unknown;
  readonly category?: unknown;
  readonly d?: unknown;
  readonly description?: unknown;
  readonly summary?: unknown;
}

interface CachedCatalogPayload {
  readonly ts: number;
  readonly items: ReadonlyArray<{ readonly n: string; readonly d?: string; readonly c?: string }>;
}

let memorySkills: ReadonlyArray<ServerProviderSkill> | null = null;
let inflightFetch: Promise<ReadonlyArray<ServerProviderSkill>> | null = null;

function toProviderSkills(
  items: ReadonlyArray<{ readonly n: string; readonly d?: string; readonly c?: string }>,
): ReadonlyArray<ServerProviderSkill> {
  const out: ServerProviderSkill[] = [];
  const seen = new Set<string>();
  for (const item of items) {
    const name = item.n.trim();
    const key = name.toLowerCase();
    if (!key || seen.has(key)) continue;
    seen.add(key);
    out.push({
      name,
      ...(item.d ? { description: item.d } : {}),
      path: `https://hanzoskills.com/skills/${encodeURIComponent(name)}/SKILL.md`,
      scope: "user",
      enabled: true,
    });
  }
  return out;
}

function readCachedCatalog(): {
  readonly skills: ReadonlyArray<ServerProviderSkill>;
  readonly fresh: boolean;
} {
  if (typeof window === "undefined") return { skills: [], fresh: false };
  try {
    const raw = window.localStorage.getItem(HANZO_SKILLS_CACHE_KEY);
    if (!raw) return { skills: [], fresh: false };
    const parsed = JSON.parse(raw) as Partial<CachedCatalogPayload>;
    if (!Array.isArray(parsed.items) || parsed.items.length === 0) {
      return { skills: [], fresh: false };
    }
    const fresh = typeof parsed.ts === "number" && Date.now() - parsed.ts < CACHE_TTL_MS;
    return { skills: toProviderSkills(parsed.items), fresh };
  } catch {
    return { skills: [], fresh: false };
  }
}

export function parseHanzoSkillsSearchJson(body: unknown): ReadonlyArray<{
  readonly n: string;
  readonly d?: string;
  readonly c?: string;
}> {
  if (!body || typeof body !== "object") return [];
  const rawList = Array.isArray(body)
    ? body
    : Array.isArray((body as { s?: unknown }).s)
      ? (body as { s: unknown[] }).s
      : Array.isArray((body as { skills?: unknown }).skills)
        ? (body as { skills: unknown[] }).skills
        : [];
  const out: Array<{ readonly n: string; readonly d?: string; readonly c?: string }> = [];
  for (const row of rawList) {
    if (!row || typeof row !== "object") continue;
    const r = row as CompactSkillEntry;
    const rawName =
      typeof r.i === "string"
        ? r.i
        : typeof r.id === "string"
          ? r.id
          : typeof r.name === "string"
            ? r.name
            : "";
    const n = rawName.trim();
    if (!n) continue;
    const rawDesc =
      typeof r.d === "string"
        ? r.d
        : typeof r.description === "string"
          ? r.description
          : typeof r.summary === "string"
            ? r.summary
            : "";
    const d = rawDesc.trim();
    const rawCat =
      typeof r.c === "string" ? r.c : typeof r.category === "string" ? r.category : "";
    const c = rawCat.trim();
    out.push({ n, ...(d ? { d } : {}), ...(c ? { c } : {}) });
  }
  return out;
}

async function fetchHanzoSkillsCatalog(): Promise<ReadonlyArray<ServerProviderSkill>> {
  if (inflightFetch) return inflightFetch;
  inflightFetch = (async () => {
    try {
      const res = await fetch(HANZO_SKILLS_INDEX_URL, {
        headers: { Accept: "application/json" },
      });
      if (!res.ok) return memorySkills ?? [];
      const body = (await res.json()) as unknown;
      const compact = parseHanzoSkillsSearchJson(body);
      if (compact.length === 0) return memorySkills ?? [];
      const skills = toProviderSkills(compact);
      memorySkills = skills;
      try {
        if (typeof window !== "undefined" && window.localStorage) {
          window.localStorage.setItem(
            HANZO_SKILLS_CACHE_KEY,
            JSON.stringify({ ts: Date.now(), items: compact } satisfies CachedCatalogPayload),
          );
        }
      } catch {
        // ignore storage quota errors
      }
      return skills;
    } catch {
      return memorySkills ?? [];
    } finally {
      inflightFetch = null;
    }
  })();
  return inflightFetch;
}

/**
 * Loads the full hanzoskills.com catalog (1,479+ skills including `ui`, `ui-port`, etc.)
 * with instant localStorage caching and background refresh for both Chat and Dev composers.
 */
export function useHanzoSkillsCatalog(): ReadonlyArray<ServerProviderSkill> {
  const [skills, setSkills] = useState<ReadonlyArray<ServerProviderSkill>>(() => {
    if (memorySkills && memorySkills.length > 0) return memorySkills;
    const cached = readCachedCatalog();
    if (cached.skills.length > 0) {
      memorySkills = cached.skills;
      return cached.skills;
    }
    return [];
  });

  // oxlint-disable-next-line hanzo/no-unreasoned-state-sync -- hydrates the shared hanzoskills.com catalog once per session
  useEffect(() => {
    if (typeof window === "undefined") return;
    const cached = readCachedCatalog();
    if (cached.fresh && cached.skills.length > 0) {
      if (skills.length === 0) setSkills(cached.skills);
      return;
    }
    let live = true;
    void fetchHanzoSkillsCatalog().then((loaded) => {
      if (live && loaded.length > 0) setSkills(loaded);
    });
    return () => {
      live = false;
    };
  }, [skills.length]);

  return skills;
}
