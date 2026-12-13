import type { ServerProviderSkill } from "@hanzo/dev-contracts";

/**
 * The skills a composer lists: this machine's enabled ones, the org's own when signed in, the public
 * catalog, then the built-ins. A name appears once, first source winning. Signed out, or refused, the
 * org's list is empty and the rest still list.
 */
export function mergeComposerSkills(
  sources: ReadonlyArray<ReadonlyArray<ServerProviderSkill>>,
): ReadonlyArray<ServerProviderSkill> {
  const seen = new Set<string>();
  const out: ServerProviderSkill[] = [];
  for (const skill of sources.flat()) {
    const key = skill.name.trim().toLowerCase();
    if (!key || seen.has(key)) continue;
    seen.add(key);
    out.push(skill);
  }
  return out;
}
