import "~/index.css";

import { EnvironmentId } from "@hanzo/dev-contracts";
import { describe, expect, it, vi } from "vite-plus/test";
import { page, userEvent } from "vite-plus/test/browser";

import { render } from "../../../test/render";
import { DraftId, type ComposerFileAttachment } from "../../composerDraftStore";
import { ComposerAttachmentFileList, ComposerQueuedAttachmentRow } from "./ComposerAttachmentStrip";

function makeFile(id: string, name: string): ComposerFileAttachment {
  return {
    type: "file",
    id,
    name,
    mimeType: "text/plain",
    sizeBytes: 2048,
    file: new File(["hello"], name, { type: "text/plain" }),
  };
}

describe("ComposerAttachmentStrip narrow viewport ergonomics", () => {
  it("keeps file attachment chips removable and bounded without horizontal overflow at 320px", async () => {
    const previous = { width: window.innerWidth, height: window.innerHeight };
    await page.viewport(320, 640);
    try {
      const onPreviewFile = vi.fn();
      const onRemoveFile = vi.fn();
      const files = Array.from({ length: 8 }, (_, index) =>
        makeFile(
          `file-${index}`,
          `very-long-attachment-filename-segment-number-${index}-for-narrow-mobile-viewport.txt`,
        ),
      );
      await using screen = await render(
        <div style={{ width: 288 }}>
          <ComposerAttachmentFileList
            files={files}
            resolvedTheme="dark"
            supportsAttachmentUploads
            maxFileAttachmentBytes={10_000_000}
            fileStagingLimit={10_000_000}
            environmentId={EnvironmentId.make("local")}
            attachmentDraftTarget={DraftId.make("draft-1")}
            canOperateThread
            onPreviewFile={onPreviewFile}
            onRemoveFile={onRemoveFile}
          />
        </div>,
        { router: false },
      );

      const list = screen.container.firstElementChild!.firstElementChild as HTMLElement;
      expect(list.scrollWidth).toBeLessThanOrEqual(289);
      expect(list.getBoundingClientRect().height).toBeLessThanOrEqual(165);

      const removeFirst = screen.getByRole("button", {
        name: `Remove ${files[0]!.name}`,
      });
      await userEvent.click(removeFirst);
      expect(onRemoveFile).toHaveBeenCalledExactlyOnceWith("file-0");
    } finally {
      await page.viewport(previous.width, previous.height);
    }
  });

  it("clamps long queued attachment names and triggers removal at 320px", async () => {
    const previous = { width: window.innerWidth, height: window.innerHeight };
    await page.viewport(320, 640);
    try {
      const onRemove = vi.fn();
      const longName = "supercalifragilisticexpialidocious_attachment_document_2026.pdf";
      await using screen = await render(
        <div style={{ width: 288 }}>
          <ComposerQueuedAttachmentRow
            attachments={[
              {
                attachment: {
                  type: "file",
                  id: "queued-1",
                  name: longName,
                  mimeType: "application/pdf",
                  sizeBytes: 4096,
                },
                url: null,
              },
            ]}
            onRemove={onRemove}
          />
        </div>,
        { router: false },
      );

      const container = screen.container.firstElementChild as HTMLElement;
      expect(container.scrollWidth).toBeLessThanOrEqual(289);

      await userEvent.click(screen.getByRole("button", { name: `Remove ${longName}` }));
      expect(onRemove).toHaveBeenCalledExactlyOnceWith("queued-1");
    } finally {
      await page.viewport(previous.width, previous.height);
    }
  });
});
