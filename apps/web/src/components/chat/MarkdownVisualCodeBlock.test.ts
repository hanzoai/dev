import { describe, expect, it } from "vite-plus/test";

import { shouldAutoPreviewHtml } from "./MarkdownVisualCodeBlock";

describe("shouldAutoPreviewHtml", () => {
  it("auto-previews rich HTML profile cards and interactive widgets", () => {
    const card = `<div class="card"><img src="https://example.com/a.png" /><h2>Antje Worring</h2><a href="https://www.linkedin.com/in/antje-worring/">LinkedIn</a></div>`;
    expect(shouldAutoPreviewHtml(card)).toBe(true);
  });

  it("keeps tiny inline HTML snippets in code view by default", () => {
    expect(shouldAutoPreviewHtml("<span>hi</span>")).toBe(false);
    expect(shouldAutoPreviewHtml("<br/>")).toBe(false);
  });
});
