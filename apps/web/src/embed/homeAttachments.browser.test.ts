import { describe, expect, it } from "vite-plus/test";

import { readAttachments, readAttachmentsWithFailures } from "./homeAttachments";

describe("readAttachments", () => {
  it("reads a text file inline, an image as a data URL, and skips a file with no bytes", async () => {
    const out = await readAttachments(
      [{ file: new File([new Uint8Array([137, 80])], "a.png", { type: "image/png" }) } as never],
      [
        { file: new File(["hello"], "n.md", { type: "text/markdown" }) } as never,
        { file: new File([new Uint8Array([1])], "d.pdf", { type: "application/pdf" }) } as never,
        { file: null } as never,
      ],
    );
    expect(out.map((a) => a.kind)).toEqual(["image", "text", "file"]);
    expect(out[0]).toMatchObject({ dataUrl: expect.stringMatching(/^data:image\/png;base64,/) });
    expect(out[1]).toEqual({ kind: "text", name: "n.md", text: "hello" });
  });

  it("preserves surviving attachments and reports per-file failures for unreadable or missing files", async () => {
    const unreadable = new File(["x"], "broken.txt", { type: "text/plain" });
    Object.defineProperty(unreadable, "text", {
      value: () => Promise.reject(new Error("Permission denied")),
    });

    const result = await readAttachmentsWithFailures(
      [
        {
          id: "img-1",
          name: "a.png",
          file: new File([new Uint8Array([137, 80])], "a.png", { type: "image/png" }),
        } as never,
      ],
      [
        {
          id: "f-ok",
          name: "ok.md",
          file: new File(["surviving"], "ok.md", { type: "text/markdown" }),
        } as never,
        {
          id: "f-missing",
          name: "stale.pdf",
          file: null,
        } as never,
        {
          id: "f-broken",
          name: "broken.txt",
          file: unreadable,
        } as never,
      ],
    );

    expect(result.survivingImageIds).toEqual(["img-1"]);
    expect(result.survivingFileIds).toEqual(["f-ok"]);
    expect(result.attachments).toHaveLength(2);
    expect(result.failures).toEqual([
      {
        id: "f-missing",
        name: "stale.pdf",
        kind: "file",
        reason: "Reattach this file before sending.",
      },
      {
        id: "f-broken",
        name: "broken.txt",
        kind: "file",
        reason: "Permission denied",
      },
    ]);
  });
});
