import type { CloudChatAttachment } from "@hanzo/dev-client-runtime/cloud-chat";

import type { ComposerFileAttachment, ComposerImageAttachment } from "../composerDraftStore";

const dataUrl = (file: Blob): Promise<string> =>
  new Promise((resolve, reject) => {
    const reader = new FileReader();
    reader.onload = () => resolve(String(reader.result));
    reader.onerror = () => reject(reader.error ?? new Error("Could not read file."));
    reader.readAsDataURL(file);
  });

const isText = (file: File): boolean =>
  file.type.startsWith("text/") ||
  /\.(md|txt|json|ya?ml|toml|csv|tsx?|jsx?|py|go|rs|html?|css|sh)$/i.test(file.name);

export interface AttachmentReadFailure {
  readonly id: string;
  readonly name: string;
  readonly kind: "image" | "file";
  readonly reason: string;
}

export interface AttachmentReadResult {
  readonly attachments: ReadonlyArray<CloudChatAttachment>;
  readonly failures: ReadonlyArray<AttachmentReadFailure>;
  readonly survivingImageIds: ReadonlyArray<string>;
  readonly survivingFileIds: ReadonlyArray<string>;
}

const errorReason = (cause: unknown): string =>
  cause instanceof Error && cause.message.trim() !== "" ? cause.message : "Could not read file.";

/**
 * Reads every composer image and file independently so a single unreadable or missing-bytes file
 * never discards surviving attachments or loses per-file failure details.
 */
export async function readAttachmentsWithFailures(
  images: ReadonlyArray<ComposerImageAttachment>,
  files: ReadonlyArray<ComposerFileAttachment>,
): Promise<AttachmentReadResult> {
  const attachments: CloudChatAttachment[] = [];
  const failures: AttachmentReadFailure[] = [];
  const survivingImageIds: string[] = [];
  const survivingFileIds: string[] = [];

  for (const image of images) {
    try {
      attachments.push({ kind: "image", dataUrl: await dataUrl(image.file) });
      survivingImageIds.push(image.id);
    } catch (cause) {
      failures.push({
        id: image.id,
        name: image.name || "image",
        kind: "image",
        reason: errorReason(cause),
      });
    }
  }

  for (const entry of files) {
    const file = entry.file;
    if (file === null) {
      failures.push({
        id: entry.id,
        name: entry.name || "file",
        kind: "file",
        reason: "Reattach this file before sending.",
      });
      continue;
    }
    try {
      attachments.push(
        isText(file)
          ? { kind: "text", name: file.name, text: await file.text() }
          : { kind: "file", name: file.name, dataUrl: await dataUrl(file) },
      );
      survivingFileIds.push(entry.id);
    } catch (cause) {
      failures.push({
        id: entry.id,
        name: entry.name || file.name,
        kind: "file",
        reason: errorReason(cause),
      });
    }
  }

  return { attachments, failures, survivingImageIds, survivingFileIds };
}

/**
 * What the composer holds, read into what a cloud turn carries: images as data URLs, text files
 * inline, and any other file (a PDF) as a data URL the model reads itself. A file with no bytes
 * (one that needs reattaching) is left out.
 */
export async function readAttachments(
  images: ReadonlyArray<ComposerImageAttachment>,
  files: ReadonlyArray<ComposerFileAttachment>,
): Promise<ReadonlyArray<CloudChatAttachment>> {
  const { attachments } = await readAttachmentsWithFailures(images, files);
  return attachments;
}
