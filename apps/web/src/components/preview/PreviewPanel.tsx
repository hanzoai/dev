import { useGT } from "gt-react";
import {
  AuthPreviewOperateScope,
  type PreviewAnnotationPayload,
  type ScopedThreadRef,
} from "@hanzo/dev-contracts";
import { Globe, Lock } from "lucide-react";

import type { ComposerImageAttachment } from "~/composerDraftStore";
import { usePreviewAvailable } from "~/browser/previewRuntime";
import { Empty, EmptyDescription, EmptyMedia, EmptyTitle } from "~/components/ui/empty";
import { useEnvironmentScope } from "~/state/session";

import { PreviewPanelShell, type PreviewPanelMode } from "./PreviewPanelShell";
import { PreviewView } from "./PreviewView";

interface Props {
  mode: PreviewPanelMode;
  threadRef: ScopedThreadRef;
  tabId?: string | null;
  configuredUrls?: ReadonlyArray<string> | undefined;
  visible: boolean;
  onSendAnnotation?: (
    annotation: PreviewAnnotationPayload,
    image: ComposerImageAttachment | null,
  ) => void;
}

export function PreviewPanel({
  mode,
  threadRef,
  tabId,
  configuredUrls,
  visible,
  onSendAnnotation,
}: Props) {
  const available = usePreviewAvailable(threadRef.environmentId);
  const gt = useGT();
  const canOperatePreview = useEnvironmentScope(threadRef.environmentId, AuthPreviewOperateScope);
  if (!canOperatePreview || !available) {
    return (
      <PreviewPanelShell mode={mode}>
        <Empty size="compact" className="min-h-0 flex-1" role="status">
          <EmptyMedia variant="icon">
            {canOperatePreview ? (
              <Globe className="size-4.5 text-muted-foreground" aria-hidden />
            ) : (
              <Lock className="size-4.5 text-muted-foreground" aria-hidden />
            )}
          </EmptyMedia>
          <EmptyTitle>
            {canOperatePreview
              ? gt("Preview is desktop-only")
              : gt("Preview access is unavailable for this client.")}
          </EmptyTitle>
          <EmptyDescription>
            {canOperatePreview
              ? gt("Preview is only available in the Hanzo Dev desktop app.")
              : gt("Pair this client again with preview access to control browser previews.")}
          </EmptyDescription>
        </Empty>
      </PreviewPanelShell>
    );
  }

  return (
    <PreviewPanelShell mode={mode}>
      <PreviewView
        threadRef={threadRef}
        {...(tabId !== undefined ? { tabId } : {})}
        configuredUrls={configuredUrls}
        visible={visible}
        {...(onSendAnnotation ? { onSendAnnotation } : {})}
      />
    </PreviewPanelShell>
  );
}
