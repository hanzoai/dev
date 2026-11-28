import { describe, expect, it } from "vite-plus/test";

import { resolvePreviewPanelWidthBounds } from "./usePreviewPanelInlineSize";

describe("resolvePreviewPanelWidthBounds", () => {
  it("uses full desktop bounds when the container has room for both panes", () => {
    expect(resolvePreviewPanelWidthBounds(1440, 1200)).toEqual({
      minWidth: 360,
      maxWidth: 840,
    });
  });

  it("clamps minWidth down on narrow split panes so the sibling chat column is not crushed", () => {
    const bounds = resolvePreviewPanelWidthBounds(900, 650);
    expect(bounds.minWidth).toBeLessThan(360);
    expect(bounds.maxWidth).toBe(bounds.minWidth);
    expect(650 - bounds.maxWidth).toBeGreaterThanOrEqual(350);
  });

  it("never exceeds the container width on mobile viewports", () => {
    const mobile = resolvePreviewPanelWidthBounds(390, 390);
    expect(mobile.minWidth).toBeLessThanOrEqual(390);
    expect(mobile.maxWidth).toBeLessThanOrEqual(390);

    const ultraNarrow = resolvePreviewPanelWidthBounds(320, 220);
    expect(ultraNarrow.minWidth).toBe(220);
    expect(ultraNarrow.maxWidth).toBe(220);
  });
});
