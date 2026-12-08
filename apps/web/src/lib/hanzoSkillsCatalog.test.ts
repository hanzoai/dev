import { describe, expect, it } from "vite-plus/test";

import { parseHanzoSkillsSearchJson } from "./hanzoSkillsCatalog";

describe("parseHanzoSkillsSearchJson", () => {
  it("parses compact hanzoskills.com/search.json payloads including ui and ui-port", () => {
    const parsed = parseHanzoSkillsSearchJson({
      v: 1,
      t: 2,
      s: [
        { i: "ui", c: "engineering", d: "Design and build UIs on @hanzo/ui" },
        { i: "ui-port", c: "hanzo", d: "Port a reference UI with high visual parity" },
      ],
    });
    expect(parsed).toEqual([
      { n: "ui", d: "Design and build UIs on @hanzo/ui", c: "engineering" },
      { n: "ui-port", d: "Port a reference UI with high visual parity", c: "hanzo" },
    ]);
  });
});
