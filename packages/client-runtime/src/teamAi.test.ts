import { afterEach, describe, expect, it, vi } from "vite-plus/test";

import { readWebAccessToken, readWebBearerToken, readWebOrgId } from "./teamAi.ts";

const storage = () => {
  const map = new Map<string, string>();
  return {
    getItem: (key: string) => map.get(key) ?? null,
    setItem: (key: string, value: string) => void map.set(key, value),
  };
};

const host = (local: ReturnType<typeof storage>, session = storage()) => {
  vi.stubGlobal("window", { localStorage: local, sessionStorage: session });
};

afterEach(() => vi.unstubAllGlobals());

describe("the hosted session's token", () => {
  it("is the one key the host stores it under, never a generic `token` or a second name", () => {
    const local = storage();
    host(local);
    local.setItem("token", "generic");
    local.setItem("hanzo_access_token", "second");
    expect(readWebBearerToken()).toBeNull();
    local.setItem("hanzo_iam_access_token", "stored");
    expect(readWebBearerToken()).toBe("stored");
  });

  it("is an Authorization header before anything stored", async () => {
    const local = storage();
    host(local);
    local.setItem("hanzo_iam_access_token", "stored");
    expect(readWebBearerToken({ Authorization: "Bearer given" })).toBe("given");
    expect(await readWebAccessToken({ Authorization: "Bearer given" })).toBe("given");
  });

  it("is fresh from the host's own getter when it has one, else what is stored", async () => {
    const local = storage();
    const session = storage();
    host(local, session);
    session.setItem("hanzo_iam_access_token", "from-session");
    expect(await readWebAccessToken()).toBe("from-session");
    (window as unknown as Record<string, unknown>).__hanzoGetAccessToken = async () => "fresh";
    expect(await readWebAccessToken()).toBe("fresh");
    (window as unknown as Record<string, unknown>).__hanzoGetAccessToken = async () => {
      throw new Error("host failed");
    };
    expect(await readWebAccessToken()).toBe("from-session");
  });

  it("names its org by header or the one stored key", () => {
    const local = storage();
    host(local);
    expect(readWebOrgId()).toBeNull();
    local.setItem("hanzo_iam_current_org", "hanzo");
    expect(readWebOrgId()).toBe("hanzo");
    expect(readWebOrgId({ "X-Org-Id": "zoo" })).toBe("zoo");
  });
});
