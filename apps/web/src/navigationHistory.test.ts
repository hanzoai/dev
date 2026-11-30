import { useSyncExternalStore } from "react";
import { afterEach, describe, expect, it, vi } from "vite-plus/test";

import { canNavigateHistory, useCanNavigateHistory } from "./navigationHistory";

vi.mock("react", () => ({
  useSyncExternalStore: vi.fn((_subscribe, getSnapshot) => getSnapshot()),
}));

afterEach(() => {
  vi.unstubAllGlobals();
  vi.clearAllMocks();
});

describe("navigation history", () => {
  it("disables both directions and allows cleanup without the Navigation API", () => {
    vi.stubGlobal("window", {});

    expect(useCanNavigateHistory("back")).toBe(false);
    expect(canNavigateHistory("forward")).toBe(false);

    const [subscribe] = vi.mocked(useSyncExternalStore).mock.calls[0]!;
    expect(() => subscribe(vi.fn())()).not.toThrow();
  });

  it("reads both directions and unsubscribes from the Navigation API", () => {
    const navigation = Object.assign(new EventTarget(), {
      canGoBack: true,
      canGoForward: false,
    });
    vi.stubGlobal("window", { navigation });

    expect(useCanNavigateHistory("back")).toBe(true);
    expect(canNavigateHistory("forward")).toBe(false);

    const [subscribe, getSnapshot] = vi.mocked(useSyncExternalStore).mock.calls[0]!;
    const onChange = vi.fn();
    const unsubscribe = subscribe(onChange);
    navigation.canGoBack = false;
    navigation.canGoForward = true;
    navigation.dispatchEvent(new Event("currententrychange"));

    expect(onChange).toHaveBeenCalledTimes(1);
    expect(getSnapshot()).toBe(false);
    expect(canNavigateHistory("forward")).toBe(true);

    unsubscribe();
    navigation.dispatchEvent(new Event("currententrychange"));
    expect(onChange).toHaveBeenCalledTimes(1);
  });
});
