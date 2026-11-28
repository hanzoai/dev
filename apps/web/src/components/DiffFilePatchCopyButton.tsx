import type { FileDiffMetadata } from "@pierre/diffs";
import { useGT } from "gt-react";
import { CheckIcon, ClipboardCopyIcon } from "lucide-react";
import { useRef } from "react";
import { useCopyToClipboard } from "../hooks/useCopyToClipboard";
import { formatFileDiffPatch } from "../lib/diffRendering";
import { ANCHORED_COPY_TOAST_TIMEOUT_MS, showAnchoredCopyErrorToast } from "./ui/anchoredCopyToast";
import { Button } from "./ui/button";
import { Tooltip, TooltipPopup, TooltipTrigger } from "./ui/tooltip";

export function DiffFilePatchCopyButton({ fileDiff }: { fileDiff: FileDiffMetadata }) {
  const gt = useGT();
  const ref = useRef<HTMLButtonElement>(null);
  const { copyToClipboard, isCopied } = useCopyToClipboard<void>({
    onError: (error) => showAnchoredCopyErrorToast(ref, error),
    timeout: ANCHORED_COPY_TOAST_TIMEOUT_MS,
  });

  const patch = formatFileDiffPatch(fileDiff);
  if (!patch) return null;

  return (
    <Tooltip>
      <TooltipTrigger
        render={
          <Button
            ref={ref}
            size="icon-micro"
            variant="ghost-muted"
            aria-label={gt("Copy diff")}
            onClick={(event) => {
              event.stopPropagation();
              copyToClipboard(patch, undefined);
            }}
          />
        }
      >
        {isCopied ? (
          <CheckIcon className="size-3 text-success" />
        ) : (
          <ClipboardCopyIcon className="size-3" />
        )}
      </TooltipTrigger>
      <TooltipPopup>
        <p>{isCopied ? gt("Copied") : gt("Copy diff")}</p>
      </TooltipPopup>
    </Tooltip>
  );
}
