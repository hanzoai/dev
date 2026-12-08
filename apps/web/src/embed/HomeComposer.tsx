import {
  cloudChatProviders,
  cloudChatSelection,
  type CloudChatAttachment,
  type CloudChatDispatchMode,
  type CloudChatModel,
  type CloudChatQueuedTurn,
  type LocalChatModel,
} from "@hanzo/dev-client-runtime/cloud-chat";
import { type ComposerDispatchMode } from "@hanzo/dev-client-runtime/state/composer-dispatch";
import {
  EnvironmentId,
  ProjectId,
  ThreadId,
  type ModelSelection,
  type ProviderInstanceId,
  type ServerProvider,
} from "@hanzo/dev-contracts";
import { scopeThreadRef } from "@hanzo/dev-client-runtime/environment";
import { replaceComposerContextReferences } from "@hanzo/dev-shared/composerContextReferences";
import { DEFAULT_RESOLVED_KEYBINDINGS } from "@hanzo/dev-shared/keybindings";
import { useAtomValue } from "@effect/atom-react";
import { msg, useGT, useMessages } from "gt-react";
import { XIcon } from "lucide-react";
import { useEffect, useLayoutEffect, useRef, useState, type ReactNode } from "react";

import { ChatComposer, type ChatComposerHandle } from "../components/chat/ChatComposer";
import { ComposerSurface } from "../components/chat/ComposerSurface";
import type { ComposerSubmissionIntent } from "../composer-logic";
import { useEnvironmentSettings } from "../hooks/useSettings";
import { useStableCallback } from "../hooks/useStableCallback";
import { useTheme } from "../hooks/useTheme";
import {
  composerTargetKey,
  DraftId,
  useComposerDraftStore,
  type ComposerFileAttachment,
  type ComposerImageAttachment,
} from "../composerDraftStore";
import { useHanzoSkillsCatalog } from "../lib/hanzoSkillsCatalog";
import { readAttachmentsWithFailures } from "./homeAttachments";
import { primaryServerKeybindingsAtom } from "../state/server";
import type { TerminalContextDraft } from "../lib/terminalContext";

const CLOUD_ENVIRONMENT = EnvironmentId.make("cloud");
const HOME_DRAFT = DraftId.make("dev-home");
const MAX_CLOUD_FILE_ATTACHMENT_BYTES = 8 * 1024 * 1024;
const NONE: readonly never[] = [];
const noop = () => {};

type ProviderSkill = ServerProvider["skills"][number];

const BUILTIN_HANZO_SKILLS: ReadonlyArray<{ readonly name: string; readonly description: string }> =
  [
    {
      name: "scientific-research",
      description: msg(
        "Hypothesis design, literature synthesis, and reproducible experiment plans",
      ),
    },
    {
      name: "security-review",
      description: msg("Threat modeling, CVE triage, and zero-trust security audit"),
    },
    {
      name: "code-review",
      description: msg("Deep diff review for correctness, edge cases, and regressions"),
    },
    { name: "bug-finder", description: msg("Root-cause diagnosis and minimal verified fixes") },
    {
      name: "frontend-design",
      description: msg("Craft polished, accessible web and desktop interfaces"),
    },
    {
      name: "api-design",
      description: msg("Schema, contract, and protocol design across services"),
    },
    {
      name: "test-writer",
      description: msg("Targeted unit, integration, and regression test suites"),
    },
    { name: "simplify", description: msg("Reduce complexity without changing external behavior") },
    {
      name: "hanzo-cloud",
      description: msg("Operate Hanzo Cloud deployments, sandboxes, and models"),
    },
    {
      name: "hanzo-dev",
      description: msg("Orchestrate Hanzo Dev threads, worktrees, and local nodes"),
    },
  ];

function readLocalEnabledSkills(): ReadonlyArray<ProviderSkill> {
  if (typeof window === "undefined") return [];
  try {
    const raw = window.localStorage.getItem("hanzo_enterprise_settings_v1:plugins");
    if (!raw) return [];
    const parsed = JSON.parse(raw) as {
      skillsAndPlugins?: Array<{
        status?: string;
        name?: string;
        description?: string;
        path?: string;
      }>;
    };
    if (!Array.isArray(parsed?.skillsAndPlugins)) return [];
    return parsed.skillsAndPlugins
      .filter(
        (item) => item?.status === "enabled" && typeof item?.name === "string" && item.name.trim(),
      )
      .map((item) => {
        const name = item.name!.trim();
        return {
          name,
          ...(typeof item.description === "string" && item.description.trim()
            ? { description: item.description.trim() }
            : {}),
          path:
            typeof item.path === "string" && item.path.trim() ? item.path.trim() : `local:${name}`,
          scope: "user" as const,
          enabled: true,
        };
      });
  } catch {
    return [];
  }
}

export interface HomeComposerAttachmentError {
  readonly name: string;
  readonly reason: string;
}

export type HomeComposerSendResult =
  | { readonly ok: true }
  | {
      readonly ok: false;
      readonly error?: string | undefined;
      readonly uncertain?: boolean | undefined;
      readonly attachmentErrors?: ReadonlyArray<HomeComposerAttachmentError> | undefined;
    };

export interface HomeComposerSendMeta {
  readonly dispatchMode: CloudChatDispatchMode;
  readonly submissionIntent?: ComposerSubmissionIntent | undefined;
}

function normalizeDispatchMode(mode: ComposerDispatchMode | undefined): CloudChatDispatchMode {
  if (mode === "steer" || mode === "queue") return mode;
  return "auto";
}

function snapshotFingerprint(
  draftKey: string,
  prompt: string,
  images: ReadonlyArray<ComposerImageAttachment>,
  files: ReadonlyArray<ComposerFileAttachment>,
): string {
  const imageSig = images.map((img) => `${img.id}:${img.name}:${img.sizeBytes}`).join(",");
  const fileSig = files.map((file) => `${file.id}:${file.name}:${file.sizeBytes}`).join(",");
  return `${draftKey}|${prompt}|${imageSig}|${fileSig}`;
}

/**
 * Dev's own composer (ChatComposer: the model picker with the Enso ring, the "+" menu, voice,
 * attachments, @ $ / ) over no environment: the providers are the cloud catalog (text-output
 * models only) plus the linked Mac's local models, and a send goes to the cloud chat controller.
 */
export function HomeComposer(props: {
  models: ReadonlyArray<CloudChatModel>;
  localModels: ReadonlyArray<LocalChatModel>;
  model: string;
  effort: string | null;
  sending: boolean;
  disabledReason: string | null;
  /** Per-conversation draft target so thread switching preserves and restores each thread's draft. */
  draftTarget?: DraftId | undefined;
  /** Whether an active turn can be steered (default true). */
  canSteer?: boolean | undefined;
  /** Follow-up turns currently queued FIFO on the selected conversation. */
  queuedTurns?: ReadonlyArray<CloudChatQueuedTurn> | undefined;
  onCancelQueuedTurn?: ((id: string) => void) | undefined;
  onSelect: (model: string, effort: string | null) => void;
  onSend: (
    prompt: string,
    attachments: ReadonlyArray<CloudChatAttachment>,
    meta?: HomeComposerSendMeta,
  ) => HomeComposerSendResult | void | Promise<HomeComposerSendResult | void>;
  /** Aborts the active streaming reply when the user clicks Stop. */
  onStop?: () => void;
  /** Optional voice conversation control placed inside the composer footer beside the mic. */
  voiceControl?: ReactNode;
  /** Whether private/incognito mode is currently active on this conversation. */
  isPrivate?: boolean;
  /** Triggered when `/private` is chosen from the slash menu or `+` Private chat toggle is flipped. */
  onTogglePrivate?: () => void;
  /** Triggered when `/persona` is chosen from the slash menu. */
  onOpenPersona?: () => void;
  /** Triggered when Web search is chosen from the `+` menu. */
  onToggleWebSearch?: () => void;
  /** Imperative setter used by starter prefix chips to populate and focus the composer without submitting. */
  seedPromptRef?: { current: ((prompt: string) => void) | null } | undefined;
  /** Said under the composer while a send is being prepared (files uploading and being read). */
  preparing?: string | null | undefined;
}) {
  const gt = useGT();
  const resolve = useMessages();
  const settings = useEnvironmentSettings(CLOUD_ENVIRONMENT);
  const serverKeybindings = useAtomValue(primaryServerKeybindingsAtom);
  const keybindings =
    serverKeybindings.length > 0 ? serverKeybindings : DEFAULT_RESOLVED_KEYBINDINGS;
  const { resolvedTheme } = useTheme();
  const composerRef = useRef<ChatComposerHandle | null>(null);
  const promptRef = useRef("");
  const imagesRef = useRef<ComposerImageAttachment[]>([]);
  const filesRef = useRef<ComposerFileAttachment[]>([]);
  const terminalRef = useRef<TerminalContextDraft[]>([]);

  const draftTarget = props.draftTarget ?? HOME_DRAFT;
  const draftTargetKey = composerTargetKey(draftTarget);
  const currentDraftTargetKeyRef = useRef(draftTargetKey);
  // oxlint-disable-next-line hanzo/no-unreasoned-state-sync -- tracks the committed draft target key so async send completion only clears/resets the originating draft
  useLayoutEffect(() => {
    currentDraftTargetKeyRef.current = draftTargetKey;
  });

  const inFlightDraftsRef = useRef(new Set<string>());
  const [preparingDraftKeys, setPreparingDraftKeys] = useState<ReadonlySet<string>>(
    () => new Set(),
  );
  const [attachmentErrorsByDraft, setAttachmentErrorsByDraft] = useState<
    Readonly<Record<string, ReadonlyArray<HomeComposerAttachmentError>>>
  >({});
  const [uncertainByDraft, setUncertainByDraft] = useState<
    Readonly<
      Record<
        string,
        {
          readonly fingerprint: string;
          readonly message: string;
          readonly dispatchMode: CloudChatDispatchMode;
        }
      >
    >
  >({});

  const isPreparingSend = preparingDraftKeys.has(draftTargetKey);
  const attachmentErrors = attachmentErrorsByDraft[draftTargetKey] ?? NONE;
  const uncertainEntry = uncertainByDraft[draftTargetKey] ?? null;

  const catalogSkills = useHanzoSkillsCatalog();
  const [remoteSkills, setRemoteSkills] = useState<ReadonlyArray<ProviderSkill>>([]);
  // oxlint-disable-next-line hanzo/no-unreasoned-state-sync -- loads account skills once for the composer `/` and `$` skill menus
  useEffect(() => {
    if (typeof window === "undefined") return;
    let live = true;
    void (async () => {
      const token = await (async () => {
        try {
          const win = window as unknown as {
            __hanzoGetAccessToken?: () => string | null | Promise<string | null>;
          };
          return (
            (await win.__hanzoGetAccessToken?.()) ||
            window.localStorage.getItem("hanzo_iam_access_token") ||
            window.sessionStorage.getItem("hanzo_iam_access_token") ||
            ""
          );
        } catch {
          return "";
        }
      })();
      if (!token || !live) return;
      const apiBase = (() => {
        try {
          return (
            window.localStorage.getItem("hanzo.desktop.cloudApi") || "https://api.hanzo.ai"
          ).replace(/\/+$/, "");
        } catch {
          return "https://api.hanzo.ai";
        }
      })();
      const res = await fetch(`${apiBase}/v1/tool/skills`, {
        headers: { Authorization: `Bearer ${token}` },
      });
      if (!res.ok || !live) return;
      const body = (await res.json()) as unknown;
      if (!live || !body || typeof body !== "object") return;
      const rows = Array.isArray(body)
        ? body
        : Array.isArray((body as { skills?: unknown }).skills)
          ? (body as { skills: unknown[] }).skills
          : Array.isArray((body as { data?: unknown }).data)
            ? (body as { data: unknown[] }).data
            : [];
      const parsed: ProviderSkill[] = [];
      for (const row of rows) {
        if (!row || typeof row !== "object") continue;
        const r = row as {
          name?: unknown;
          description?: unknown;
          shortDescription?: unknown;
          path?: unknown;
        };
        if (typeof r.name !== "string" || !r.name.trim()) continue;
        const name = r.name.trim();
        parsed.push({
          name,
          ...(typeof r.shortDescription === "string" && r.shortDescription.trim()
            ? { shortDescription: r.shortDescription.trim() }
            : {}),
          ...(typeof r.description === "string" && r.description.trim()
            ? { description: r.description.trim() }
            : {}),
          path: typeof r.path === "string" && r.path.trim() ? r.path.trim() : `cloud:${name}`,
          scope: "user",
          enabled: true,
        });
      }
      if (parsed.length > 0 && live) setRemoteSkills(parsed);
    })().catch(() => {});
    return () => {
      live = false;
    };
  }, []);

  const availableSkills: ReadonlyArray<ProviderSkill> = (() => {
    const seen = new Set<string>();
    const out: ProviderSkill[] = [];
    const builtins: ReadonlyArray<ProviderSkill> = BUILTIN_HANZO_SKILLS.map((skill) => ({
      name: skill.name,
      description: resolve(skill.description),
      path: `builtin:${skill.name}`,
      scope: "user",
      enabled: true,
    }));
    for (const skill of [
      ...readLocalEnabledSkills(),
      ...remoteSkills,
      ...catalogSkills,
      ...builtins,
    ]) {
      const key = skill.name.trim().toLowerCase();
      if (!key || seen.has(key)) continue;
      seen.add(key);
      out.push(skill);
    }
    return out;
  })();

  const providers = cloudChatProviders(props.models, props.localModels, {
    unifiedCloud: true,
    includeLocal: true,
    skills: availableSkills,
  });
  const selection: ModelSelection = cloudChatSelection(props.models, props.model, props.effort, {
    unifiedCloud: true,
  });
  const threadRef = scopeThreadRef(CLOUD_ENVIRONMENT, ThreadId.make(String(draftTarget)));

  // Keep the persisted composer draft store aligned with the controlled cloud-chat selection so a
  // stale draft override (e.g. cached enso-flash) never blocks switching back to Enso or any model.
  // oxlint-disable-next-line hanzo/no-unreasoned-state-sync -- reconciles external controlled props.model against persisted composerDraftStore selection for this draftTarget
  useLayoutEffect(() => {
    const store = useComposerDraftStore.getState();
    const existing = store.getComposerDraft(draftTarget);
    const storedSelection = existing?.modelSelectionByProvider?.[selection.instanceId];
    const mismatched =
      existing?.activeProvider !== selection.instanceId ||
      (storedSelection !== undefined && storedSelection.model !== selection.model);
    if (mismatched) {
      store.setModelSelection(draftTarget, selection, { explicit: true });
    }
  }, [draftTarget, selection.instanceId, selection.model]);

  const setDraftPreparing = (key: string, active: boolean) => {
    if (active) inFlightDraftsRef.current.add(key);
    else inFlightDraftsRef.current.delete(key);
    setPreparingDraftKeys(new Set(inFlightDraftsRef.current));
  };

  const clearDraftErrors = (key: string) => {
    setAttachmentErrorsByDraft((prev) => {
      if (!(key in prev)) return prev;
      const next = { ...prev };
      delete next[key];
      return next;
    });
  };

  // A file the composer could not take (too large, an image type it cannot read) says why here.
  const showIntakeError = useStableCallback((_thread: unknown, error: string | null) => {
    if (error === null) return;
    setAttachmentErrorsByDraft((prev) => ({
      ...prev,
      [draftTargetKey]: [{ name: gt("Attachment"), reason: error }],
    }));
  });

  const clearDraftUncertain = (key: string) => {
    setUncertainByDraft((prev) => {
      if (!(key in prev)) return prev;
      const next = { ...prev };
      delete next[key];
      return next;
    });
  };

  const dispatchDraft = useStableCallback(
    async (options: {
      readonly dispatchMode: CloudChatDispatchMode;
      readonly submissionIntent?: ComposerSubmissionIntent | undefined;
      readonly allowUncertainRetry?: boolean | undefined;
    }) => {
      const originTarget = draftTarget;
      const originKey = draftTargetKey;
      if (inFlightDraftsRef.current.has(originKey)) return;

      const rawPrompt = promptRef.current;
      // An attached file sits in the words as a reference chip; the model reads it by its name.
      const prompt = replaceComposerContextReferences(rawPrompt, (ref) => ref.label).trim();
      const images = [...imagesRef.current];
      const files = [...filesRef.current];
      if (prompt === "" && images.length === 0 && files.length === 0) return;

      const fingerprint = snapshotFingerprint(originKey, prompt, images, files);
      const existingUncertain = uncertainByDraft[originKey];
      if (
        existingUncertain !== undefined &&
        existingUncertain.fingerprint === fingerprint &&
        !options.allowUncertainRetry
      ) {
        // Guard against accidental duplicate submissions while recovery banner is active.
        return;
      }

      clearDraftErrors(originKey);
      if (existingUncertain !== undefined) clearDraftUncertain(originKey);

      setDraftPreparing(originKey, true);
      const execute = async () => {
        const readResult = await readAttachmentsWithFailures(images, files);
        if (readResult.failures.length > 0) {
          // Preserve draft text and surviving attachments; report per-file read failures clearly.
          setAttachmentErrorsByDraft((prev) => ({
            ...prev,
            [originKey]: readResult.failures.map((failure) => ({
              name: failure.name,
              reason: failure.reason,
            })),
          }));
          return;
        }

        let outcome: HomeComposerSendResult | void;
        try {
          outcome = await props.onSend(prompt, readResult.attachments, {
            dispatchMode: options.dispatchMode,
            submissionIntent: options.submissionIntent,
          });
        } catch (cause) {
          const message =
            cause instanceof Error && cause.message.trim() !== ""
              ? cause.message
              : gt("The previous submission may have started. Confirm before retrying.");
          setUncertainByDraft((prev) => ({
            ...prev,
            [originKey]: { fingerprint, message, dispatchMode: options.dispatchMode },
          }));
          return;
        }

        if (outcome && outcome.ok === false) {
          if (outcome.attachmentErrors && outcome.attachmentErrors.length > 0) {
            setAttachmentErrorsByDraft((prev) => ({
              ...prev,
              [originKey]: outcome.attachmentErrors!,
            }));
          }
          if (outcome.uncertain) {
            setUncertainByDraft((prev) => ({
              ...prev,
              [originKey]: {
                fingerprint,
                message:
                  outcome.error ??
                  gt("The previous submission may have started. Confirm before retrying."),
                dispatchMode: options.dispatchMode,
              },
            }));
          }
          // Never clear draft text or surviving attachments on failure.
          return;
        }

        // Preparation and dispatch succeeded: clear only if the user has not edited this draft meanwhile.
        const store = useComposerDraftStore.getState();
        const liveDraft = store.getComposerDraft(originTarget);
        const draftUnchanged =
          liveDraft === null ||
          (liveDraft.prompt === rawPrompt &&
            liveDraft.images.length === images.length &&
            liveDraft.files.length === files.length);
        if (draftUnchanged) {
          store.clearComposerContent?.(originTarget);
          if (currentDraftTargetKeyRef.current === originKey) {
            promptRef.current = "";
            composerRef.current?.resetCursorState();
          }
        }
      };
      try {
        await execute();
      } catch (error) {
        setDraftPreparing(originKey, false);
        throw error;
      }
      setDraftPreparing(originKey, false);
    },
  );

  const send = useStableCallback(
    (
      e?: { preventDefault: () => void },
      dispatchMode?: ComposerDispatchMode,
      submissionIntent?: ComposerSubmissionIntent,
    ) => {
      e?.preventDefault();
      void dispatchDraft({
        dispatchMode: normalizeDispatchMode(dispatchMode),
        submissionIntent,
      });
    },
  );

  const select = useStableCallback((instanceId: ProviderInstanceId, model: string) => {
    useComposerDraftStore
      .getState()
      .setModelSelection(draftTarget, { instanceId, model }, { explicit: true });
    props.onSelect(model, null);
  });
  const openProviderSetup = useStableCallback((instanceId: unknown) => {
    if (typeof window !== "undefined") {
      window.dispatchEvent(new CustomEvent("hanzo:open-providers", { detail: { instanceId } }));
    }
  });

  const seedPrompt = useStableCallback((nextPrompt: string) => {
    promptRef.current = nextPrompt;
    useComposerDraftStore.getState().setPrompt(draftTarget, nextPrompt);
    composerRef.current?.resetCursorState({
      cursor: nextPrompt.length,
      expandedCursor: nextPrompt.length,
    });
    if (typeof window !== "undefined") {
      window.requestAnimationFrame(() => {
        composerRef.current?.focusAtEnd();
      });
    } else {
      composerRef.current?.focusAtEnd();
    }
  });

  // oxlint-disable-next-line hanzo/no-unreasoned-state-sync -- exposes an imperative composer seed callback for starter prefix chips
  useLayoutEffect(() => {
    if (!props.seedPromptRef) return;
    props.seedPromptRef.current = seedPrompt;
    return () => {
      if (props.seedPromptRef) props.seedPromptRef.current = null;
    };
  }, [props.seedPromptRef, seedPrompt]);

  const queuedTurns = props.queuedTurns ?? NONE;

  return (
    <>
      {queuedTurns.length > 0 ? (
        <div
          data-testid="queued-followups"
          className="mb-2 flex flex-col gap-1 rounded-xl border border-border/70 bg-muted/40 px-3 py-2 text-xs text-muted-foreground"
        >
          <div className="font-medium text-foreground/80">
            {gt("Queued follow-ups ({count})", { count: queuedTurns.length })}
          </div>
          {queuedTurns.map((queued) => (
            <div key={queued.id} className="flex items-center justify-between gap-2">
              <span className="min-w-0 flex-1 truncate text-foreground/90">{queued.prompt}</span>
              {props.onCancelQueuedTurn ? (
                <button
                  type="button"
                  aria-label={gt("Remove queued message")}
                  onClick={() => props.onCancelQueuedTurn?.(queued.id)}
                  className="inline-flex size-5 shrink-0 cursor-pointer items-center justify-center rounded-md text-muted-foreground hover:bg-accent hover:text-foreground"
                >
                  <XIcon className="size-3" />
                </button>
              ) : null}
            </div>
          ))}
        </div>
      ) : null}
      {attachmentErrors.length > 0 ? (
        <div
          role="alert"
          data-testid="composer-attachment-errors"
          className="mb-2 flex items-start justify-between gap-2 rounded-xl border border-destructive/40 bg-destructive/5 px-3 py-2 text-xs text-destructive"
        >
          <div className="flex flex-col gap-1">
            <span className="font-medium">
              {gt("Some attachments could not be prepared. Your draft was kept.")}
            </span>
            <ul className="list-disc pl-4">
              {attachmentErrors.map((err) => (
                <li key={`${err.name}:${err.reason}`}>
                  <span className="font-medium">{err.name}:</span> {err.reason}
                </li>
              ))}
            </ul>
          </div>
          <button
            type="button"
            aria-label={gt("Dismiss attachment error")}
            onClick={() => clearDraftErrors(draftTargetKey)}
            className="inline-flex size-5 shrink-0 cursor-pointer items-center justify-center rounded-md hover:bg-destructive/10"
          >
            <XIcon className="size-3.5" />
          </button>
        </div>
      ) : null}
      {uncertainEntry ? (
        <div
          role="alert"
          data-testid="composer-uncertain-recovery"
          className="mb-2 flex flex-wrap items-center justify-between gap-2 rounded-xl border border-border bg-muted/60 px-3 py-2 text-xs text-foreground"
        >
          <span className="min-w-0 flex-1">{uncertainEntry.message}</span>
          <div className="flex items-center gap-1.5">
            <button
              type="button"
              onClick={() => {
                void dispatchDraft({
                  dispatchMode: uncertainEntry.dispatchMode,
                  allowUncertainRetry: true,
                });
              }}
              className="cursor-pointer rounded-md bg-foreground px-2.5 py-1 text-xs font-medium text-background hover:opacity-90"
            >
              {gt("Retry send")}
            </button>
            <button
              type="button"
              onClick={() => clearDraftUncertain(draftTargetKey)}
              className="cursor-pointer rounded-md px-2 py-1 text-xs text-muted-foreground hover:bg-accent hover:text-foreground"
            >
              {gt("Dismiss")}
            </button>
          </div>
        </div>
      ) : null}
      <ComposerSurface.Shell>
        <ComposerSurface.Host>
          <ChatComposer
            composerRef={composerRef}
            composerDraftTarget={draftTarget}
            environmentId={CLOUD_ENVIRONMENT}
            canOperateThread
            environmentless
            attachmentUploadsCapabilityKnown
            supportsAttachmentUploads
            supportsQuestionAttachments={false}
            maxFileAttachmentBytes={MAX_CLOUD_FILE_ATTACHMENT_BYTES}
            routeKind="draft"
            routeThreadRef={threadRef}
            draftId={draftTarget}
            multipleModelSelections={null}
            supportsMultipleModels={false}
            onMultipleModelSelectionsChange={noop}
            activeThreadId={null}
            activeThread={undefined}
            activeThreadRuns={NONE}
            promptHistoryEntries={NONE}
            forceExpandedOnMobile={false}
            projectSelectionRequired={false}
            phase={props.sending ? "running" : "ready"}
            canSteer={props.canSteer ?? true}
            canInterrupt={props.sending && Boolean(props.onStop)}
            isSendBusy={isPreparingSend}
            canResume={false}
            sendDisabledReason={props.disabledReason}
            isPreparingWorktree={false}
            bannerItems={NONE}
            resumeCompactionTokens={null}
            keepFullHistory={false}
            onToggleKeepFullHistory={noop}
            environmentUnavailable={null}
            activePendingApproval={null}
            pendingApprovals={[]}
            onHeldRequestIdsChange={noop}
            pendingUserInputs={[]}
            activePendingIsResponding={false}
            respondingRequestIds={[]}
            runtimeMode={"auto" as never}
            lockedProvider={null}
            providerStatuses={providers as never}
            providerCatalogKnown
            activeProjectDefaultModelSelection={selection}
            activeThreadModelSelection={selection}
            activeProjectId={null as ProjectId | null}
            compactThreadUnavailable
            compactDisabled
            resolvedTheme={resolvedTheme}
            settings={settings}
            keybindings={keybindings}
            getShortcutContext={() => ({
              terminalFocus: false,
              terminalOpen: false,
              previewFocus: false,
              previewOpen: false,
              isWeb: true,
              isDesktop: false,
              editableFocus: true,
              modelPickerOpen: composerRef.current?.isModelPickerOpen() ?? false,
            })}
            terminalOpen={false}
            gitCwd={null}
            pullRequestProjectId={null}
            pullRequestRepository={null}
            threadPullRequests={undefined}
            onComposerOverlayHeightChange={noop}
            permissionsShownInStrip
            promptRef={promptRef}
            composerImagesRef={imagesRef}
            composerFilesRef={filesRef}
            composerTerminalContextsRef={terminalRef}
            onPageScrollKeyDown={noop}
            onPageScrollKeyUp={noop}
            onPageScrollRelease={noop}
            editingQueuedAttachments={null}
            onRemoveEditingQueuedAttachment={noop}
            onCompactContext={noop}
            onSend={send}
            onResume={noop}
            onInterrupt={props.onStop ?? noop}
            onSelectActivePendingUserInputOption={noop}
            onAdvanceActivePendingUserInput={noop}
            onDismissActivePendingUserInput={noop}
            onPreviousActivePendingUserInputQuestion={noop}
            onChangeActivePendingUserInputCustomAnswer={noop}
            onProviderModelSelect={select as never}
            onOpenProviderSetup={openProviderSetup as never}
            getModelDisabledReason={() => null}
            handleRuntimeModeChange={noop}
            focusComposer={() => composerRef.current?.focusAtEnd()}
            scheduleComposerFocus={() => composerRef.current?.focusAtEnd()}
            setThreadError={showIntakeError}
            onExpandImage={noop}
            onFileOpen={noop}
            extraPrimaryActions={props.voiceControl}
            {...(props.onTogglePrivate
              ? { onTogglePrivate: props.onTogglePrivate, isPrivate: Boolean(props.isPrivate) }
              : {})}
            {...(props.onOpenPersona ? { onOpenPersona: props.onOpenPersona } : {})}
            {...(props.onToggleWebSearch ? { onToggleWebSearch: props.onToggleWebSearch } : {})}
          />
        </ComposerSurface.Host>
      </ComposerSurface.Shell>
      {props.preparing ? (
        <div
          className="flex items-center gap-2 px-1 pt-1 text-xs text-muted-foreground"
          data-testid="composer-extras"
        >
          <span role="status">{props.preparing}</span>
        </div>
      ) : null}
    </>
  );
}
