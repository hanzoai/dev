import { createElement as h } from "react";
import { renderToStaticMarkup } from "react-dom/server";
import { describe, expect, it } from "vitest";

import { vi } from "vitest";

const { box } = vi.hoisted(() => {
  const el = (type: string, props: Record<string, unknown>) => ({
    $$typeof: Symbol.for("react.transitional.element"),
    type,
    key: null,
    ref: null,
    props,
    _owner: null,
    _store: {},
  });
  const clean = (props: Record<string, unknown>) => {
    const out: Record<string, unknown> = {};
    for (const [k, v] of Object.entries(props)) {
      if (k === "children" || k === "role" || k.startsWith("data-") || k.startsWith("aria-")) {
        out[k] = v;
      }
    }
    return out;
  };
  return {
    box: (props: Record<string, unknown>) => el("div", clean(props)),
  };
});

vi.mock("@hanzo/gui", () => ({ ScrollView: box, SizableText: box, XStack: box, YStack: box }));
vi.mock("@hanzo/ui/chat", () => ({
  Code: ({ language, children }: { language?: string; children?: unknown }) =>
    box({ "data-code-lang": language, children }),
}));

const { Prose } = await import("./prose.tsx");

const payload = JSON.stringify({
  version: "v1.0",
  createSurface: {
    surfaceId: "picker-1",
    root: "card",
    components: [
      { id: "card", component: "Card", title: "Schedule Run", children: ["btn"] },
      {
        id: "btn",
        component: "Button",
        label: "Confirm slot",
        action: { event: { name: "slot.confirm", context: { slot: "09:00" } } },
      },
    ],
  },
});

describe("Prose A2UI fenced block rendering", () => {
  it("renders a2ui, json+a2ui, and application/json+a2ui fences via A2UISurface", () => {
    for (const lang of ["a2ui", "json+a2ui", "application/json+a2ui"]) {
      const html = renderToStaticMarkup(
        h(Prose, {
          text: `Choose a time:\n\n\`\`\`${lang}\n${payload}\n\`\`\``,
          onA2UIAction: () => {},
        }),
      );
      expect(html).toContain('data-slot="prose-a2ui"');
      expect(html).toContain('data-slot="a2ui-surface"');
      expect(html).toContain('data-surface-id="picker-1"');
      expect(html).toContain("Schedule Run");
      expect(html).toContain("Confirm slot");
      expect(html).not.toContain('disabled=""');
    }
  });

  it("renders read-only when onA2UIAction is omitted and falls back to Code for invalid payloads", () => {
    const readOnlyHtml = renderToStaticMarkup(h(Prose, { text: `\`\`\`a2ui\n${payload}\n\`\`\`` }));
    expect(readOnlyHtml).toContain('data-slot="a2ui-surface"');
    expect(readOnlyHtml).toContain('disabled=""');

    const fallbackHtml = renderToStaticMarkup(h(Prose, { text: "```a2ui\n{not-json\n```" }));
    expect(fallbackHtml).not.toContain('data-slot="a2ui-surface"');
    expect(fallbackHtml).toContain('data-code-lang="a2ui"');
  });
});
