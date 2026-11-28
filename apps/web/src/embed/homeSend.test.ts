import { describe, expect, it, vi } from "vite-plus/test";

import { prepareTurn } from "./homeSend";

const json = (body: unknown, status = 200) =>
  new Response(JSON.stringify(body), { status, headers: { "content-type": "application/json" } });

describe("prepareTurn", () => {
  it("settles uploads independently on partial failure, keeping surviving uploads and reporting per-file errors", async () => {
    const statusUpdates: Array<string | null> = [];
    const fetchMock = vi.fn(async (url: string, init?: RequestInit) => {
      const u = String(url);
      if (u.startsWith("data:")) {
        return new Response(new Uint8Array([1, 2, 3]), {
          headers: { "content-type": "application/pdf" },
        });
      }
      if (u.endsWith("/v1/s3/buckets")) return json({ buckets: [{ name: "acme" }] });
      if (u.includes("/objects")) {
        const body = JSON.parse(String(init?.body)) as { key: string };
        return json({ url: `https://upload.test/${body.key}` });
      }
      if (u.startsWith("https://upload.test/")) {
        if (u.includes("bad.pdf")) return new Response("boom", { status: 500 });
        return new Response("", { status: 200 });
      }
      if (u.endsWith("/v1/knowledge/files")) {
        const body = JSON.parse(String(init?.body)) as { key: string };
        return json({
          id: "wf-good",
          name: body.key.includes("good.pdf") ? "good.pdf" : "other.pdf",
          type: "application/pdf",
          size: 3,
          status: "ready",
        });
      }
      return json({}, 404);
    });

    vi.stubGlobal("fetch", fetchMock);
    try {
      const result = await prepareTurn({
        auth: { accessToken: "tok", orgId: "acme" },
        options: { baseUrl: "https://api.test", fetch: fetchMock as never },
        prompt: "Compare both PDFs",
        attachments: [
          { kind: "text", name: "notes.md", text: "inline note" },
          { kind: "file", name: "good.pdf", dataUrl: "data:application/pdf;base64,AQID" },
          { kind: "file", name: "bad.pdf", dataUrl: "data:application/pdf;base64,AQID" },
        ],
        history: [],
        persona: null,
        say: (message) => statusUpdates.push(message),
      });

      expect(result.uploaded).toHaveLength(1);
      expect(result.uploaded[0]?.id).toBe("wf-good");
      expect(result.attachments).toEqual([{ kind: "text", name: "notes.md", text: "inline note" }]);
      expect(result.failedUploads).toEqual([{ name: "bad.pdf", reason: "The store answered 500" }]);
      expect(result.prompt).toBe("Compare both PDFs");
      expect(statusUpdates.at(-1)).toBeNull();
    } finally {
      vi.unstubAllGlobals();
    }
  });
});
