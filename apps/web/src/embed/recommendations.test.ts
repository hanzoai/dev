import { describe, expect, it } from "vite-plus/test";

import {
  CHAT_RECOMMENDATIONS,
  DEV_RECOMMENDATIONS,
  isIncompleteStarterPrompt,
} from "./recommendations";

describe("isIncompleteStarterPrompt", () => {
  it("flags open-ended starter prefixes so they seed the composer instead of auto-submitting", () => {
    expect(isIncompleteStarterPrompt("Write a clear, concise draft for ")).toBe(true);
    expect(
      isIncompleteStarterPrompt(
        "Review this code for bugs, edge cases, and performance improvements: ",
      ),
    ).toBe(true);
    expect(
      isIncompleteStarterPrompt(
        "Compare architectural trade-offs with citations and prototype the cleanest solution for ",
      ),
    ).toBe(true);
    expect(isIncompleteStarterPrompt("Outline a design for:")).toBe(true);
  });

  it("treats self-contained sentences as ready to submit", () => {
    for (const rec of CHAT_RECOMMENDATIONS) {
      expect(isIncompleteStarterPrompt(rec.prompt)).toBe(false);
    }
    expect(isIncompleteStarterPrompt(DEV_RECOMMENDATIONS[0]!.prompt)).toBe(false);
    expect(isIncompleteStarterPrompt(DEV_RECOMMENDATIONS[3]!.prompt)).toBe(true);
  });
});
