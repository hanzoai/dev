import { listOrgSkills } from "@hanzo/dev-client-runtime/cloud-chat";
import type { ServerProviderSkill } from "@hanzo/dev-contracts";
import { describe, expect, it } from "vite-plus/test";

import { mergeComposerSkills } from "./composerSkills";

const skill = (name: string, path = `p:${name}`): ServerProviderSkill => ({
  name,
  path,
  scope: "user",
  enabled: true,
});

const catalog = [skill("ui"), skill("acceptance")];
const org = new Response(JSON.stringify({ skills: [{ name: "triage" }, { name: "ui" }] }), {
  status: 200,
});

describe("skills always list", () => {
  it("signed out lists the public catalog", async () => {
    const orgSkills = await listOrgSkills({ accessToken: null }, { fetch: async () => org });
    expect(mergeComposerSkills([[], orgSkills, catalog]).map((s) => s.name)).toEqual([
      "ui",
      "acceptance",
    ]);
  });

  it("signed in lists the org's skills first, then the rest of the catalog", async () => {
    const orgSkills = await listOrgSkills({ accessToken: "tok" }, { fetch: async () => org });
    const merged = mergeComposerSkills([[], orgSkills, catalog]);
    expect(merged.map((s) => s.name)).toEqual(["triage", "ui", "acceptance"]);
    expect(merged.find((s) => s.name === "ui")?.path).toBe("cloud:ui");
  });

  it("a 401 on the org's list is the public catalog, with no error to show", async () => {
    const refused = async () =>
      new Response('{"detail":"a validated principal is required"}', { status: 401 });
    const orgSkills = await listOrgSkills({ accessToken: "stale" }, { fetch: refused });
    expect(orgSkills).toEqual([]);
    expect(mergeComposerSkills([[], orgSkills, catalog]).map((s) => s.name)).toEqual([
      "ui",
      "acceptance",
    ]);
  });

  it("lists a name once, whichever source says it first", () => {
    expect(
      mergeComposerSkills([[skill("a", "local")], [skill("A", "org")], [skill("b")]]).map(
        (s) => s.path,
      ),
    ).toEqual(["local", "p:b"]);
  });
});
