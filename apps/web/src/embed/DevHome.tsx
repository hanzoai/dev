import "./embedded";
import { formatA2UIActionMessage, type A2UIActionEvent } from "@hanzo/ui/a2ui";
import { said, type CloudChatAttachment } from "@hanzodev/client-runtime/cloud-chat";
import { msg, T, useGT, useMessages, Var } from "gt-react";
import {
  CheckIcon,
  CloudIcon,
  CopyIcon,
  GlobeIcon,
  LaptopIcon,
  LockIcon,
  PencilIcon,
  RotateCcwIcon,
  UserRoundIcon,
  XIcon,
} from "lucide-react";
import { useEffect, useRef, useState, type ReactNode } from "react";

import ChatMarkdown from "../components/ChatMarkdown";
import { Menu, MenuItem, MenuPopup, MenuTrigger } from "../components/ui/menu";
import { I18nProvider } from "../i18n/I18nProvider";
import { m, type MessageResolver } from "../i18n/messages";
import { startI18n, whenLocaleReady } from "../i18n/runtime";
import { AppAtomRegistryProvider } from "../rpc/atomRegistry";
import {
  HomeComposer,
  type HomeComposerSendMeta,
  type HomeComposerSendResult,
} from "./HomeComposer";
import { threadFor } from "./chatOrder";
import { TalkMode } from "./TalkMode";
import { useHomeChat } from "./homeChat";
import { prepareTurn } from "./homeSend";
import type { DevCloud, DevEnvironment } from "./runtime";

let ready: Promise<unknown> | null = null;
const ensure = () => (ready ??= Promise.resolve(startI18n()).then(whenLocaleReady));

const CHAT_RECOMMENDATIONS: ReadonlyArray<{ readonly label: string; readonly prompt: string }> = [
  {
    label: msg("Exoplanet spectroscopy"),
    prompt:
      "Walk me through analyzing JWST transmission spectra to detect biosignatures like methane and DMS on temperate exoplanets, including noise modeling and false-positive checks.",
  },
  {
    label: msg("CRISPR prime editing"),
    prompt:
      "Design a CRISPR prime-editing pegRNA strategy to correct a point mutation in a human gene, comparing PBS/RTT lengths, off-target risks, and validation assays.",
  },
  {
    label: msg("Quantum error correction"),
    prompt:
      "Compare surface-code logical qubits and qLDPC codes from first principles, with error thresholds and a worked syndrome-decoding example.",
  },
  {
    label: msg("Decentralized training"),
    prompt:
      "Compare DiLoCo, asynchronous gradient compression, and pipeline parallelism for training frontier AI models across geo-distributed consumer GPUs.",
  },
];

const DEV_RECOMMENDATIONS: ReadonlyArray<{ readonly label: string; readonly prompt: string }> = [
  {
    label: msg("Review git diff"),
    prompt: "Review my latest changes and flag any risks, edge cases, or regressions.",
  },
  {
    label: msg("Fix failing tests"),
    prompt: "Run the test suite, diagnose any failures, and implement minimal verified fixes.",
  },
  {
    label: msg("Benchmark & profile"),
    prompt: "Profile the hottest path in this repo, design a reproducible microbenchmark, and optimize it.",
  },
  {
    label: msg("Research & prototype"),
    prompt: "Compare architectural trade-offs with citations and prototype the cleanest solution for ",
  },
];

interface DevHandoffBlocked {
  readonly prompt: string;
  readonly attachments: ReadonlyArray<CloudChatAttachment>;
  readonly meta?: HomeComposerSendMeta | undefined;
  readonly reason: string;
  readonly destinationLabel: string | null;
}

export function isExecutionEnvironmentReady(env: DevEnvironment | null): env is DevEnvironment {
  if (env === null || !env.available) return false;
  return env.kind === "machine" || env.kind === "cloud" || env.runtime !== undefined;
}

function readSignedInFirstName(): string | null {
  try {
    const winName = (window as unknown as { __hanzoUserName?: string }).__hanzoUserName;
    if (typeof winName === "string" && winName.trim()) {
      const first = winName.trim().split(/\s+/)[0];
      if (first) return first;
    }
    const rawUser = window.localStorage.getItem("hanzo_iam_user");
    if (rawUser) {
      const parsed = JSON.parse(rawUser) as Record<string, unknown>;
      const full =
        (typeof parsed.displayName === "string" && parsed.displayName) ||
        (typeof parsed.given_name === "string" && parsed.given_name) ||
        (typeof parsed.name === "string" && parsed.name) ||
        "";
      const first = full.trim().split(/\s+/)[0];
      if (first) return first;
    }
    const token = window.localStorage.getItem("hanzo_iam_access_token");
    if (token) {
      const part = token.split(".")[1];
      if (part) {
        const b64 = part.replace(/-/g, "+").replace(/_/g, "/");
        const padded = b64 + "=".repeat((4 - (b64.length % 4)) % 4);
        const claims = JSON.parse(atob(padded)) as Record<string, unknown>;
        const full =
          (typeof claims.given_name === "string" && claims.given_name) ||
          (typeof claims.name === "string" && claims.name) ||
          (typeof claims.displayName === "string" && claims.displayName) ||
          "";
        const first = full.trim().split(/\s+/)[0];
        if (first) return first;
      }
    }
  } catch {
    // ignore storage or JWT parse errors
  }
  return null;
}

function dynamicGreeting(
  mode: "chat" | "dev",
  firstName: string | null,
  resolve: MessageResolver = m,
): string {
  const hour = new Date().getHours();
  if (mode === "dev") {
    if (!firstName) return resolve(msg("Build what's next."));
    return resolve(
      hour < 12
        ? msg("Good morning, {name}. What are we building?", { name: firstName })
        : hour < 18
          ? msg("Good afternoon, {name}. What are we building?", { name: firstName })
          : msg("Good evening, {name}. What are we building?", { name: firstName }),
    );
  }
  if (!firstName) return resolve(msg("What's next?"));
  return resolve(
    hour < 12
      ? msg("Good morning, {name}.", { name: firstName })
      : hour < 18
        ? msg("Good afternoon, {name}.", { name: firstName })
        : msg("Good evening, {name}.", { name: firstName }),
  );
}

export interface DevHomeProps {
  cloud: DevCloud;
  mode: "chat" | "dev";
  environments: readonly DevEnvironment[];
  environment: string | null;
  onEnvironment: (id: string) => void;
  onHandoff?: (
    environment: DevEnvironment,
    prompt: string,
    options?: { readonly model?: string | undefined; readonly effort?: string | null | undefined; readonly runtimeMode?: string | undefined },
  ) => void | Promise<void>;
  conversation?: string | null;
  onConversation?: (id: string | null) => void;
  className?: string;
}

function EnvironmentChip(props: {
  environments: readonly DevEnvironment[];
  environment: string | null;
  onEnvironment: (id: string) => void;
}) {
  const available = props.environments.filter((e) => e.available);
  if (available.length === 0) return null;
  const chosen = available.find((e) => e.id === props.environment) ?? available[0];
  if (!chosen) return null;
  return (
    <Menu>
      <MenuTrigger
        data-testid="environment-chip"
        // oxlint-disable-next-line shadcn/no-restyle -- MenuTrigger draws a bare button here; this borderless text chip is the embed composer's own look, not a menu-trigger variant
        className="inline-flex items-center gap-1.5 rounded-md px-2 py-1 text-xs text-muted-foreground hover:bg-accent"
      >
        {chosen.kind === "cloud" ? (
          <CloudIcon className="size-3.5" />
        ) : (
          <LaptopIcon className="size-3.5" />
        )}
        {chosen.label}
      </MenuTrigger>
      <MenuPopup align="start" side="top">
        {available.map((e) => (
          <MenuItem key={e.id} onClick={() => props.onEnvironment(e.id)}>
            {e.kind === "cloud" ? (
              <CloudIcon className="size-4" />
            ) : (
              <LaptopIcon className="size-4" />
            )}
            <span>{e.label}</span>
            {e.id === chosen.id ? <CheckIcon className="ml-2 size-4" /> : null}
          </MenuItem>
        ))}
      </MenuPopup>
    </Menu>
  );
}

function Home(props: DevHomeProps): ReactNode {
  const [preparing, setPreparing] = useState<string | null>(null);
  const [firstName, setFirstName] = useState<string | null>(() => readSignedInFirstName());
  const [personaMenuOpen, setPersonaMenuOpen] = useState(false);
  const [webSearchOn, setWebSearchOn] = useState(false);
  const [copiedIdx, setCopiedIdx] = useState<number | null>(null);
  const [editing, setEditing] = useState<{
    readonly key: string | null;
    readonly index: number;
    readonly draft: string;
  } | null>(null);
  const [handoffBlocked, setHandoffBlocked] = useState<DevHandoffBlocked | null>(null);
  const scrollRef = useRef<HTMLDivElement | null>(null);
  const stickToBottomRef = useRef(true);
  const prevConversationRef = useRef<string | null | undefined>(props.conversation);
  const gt = useGT();
  const resolve = useMessages();
  const selectedEnvironment = props.environments.find((e) => e.id === props.environment) ?? null;
  const machine = selectedEnvironment?.kind === "machine" ? selectedEnvironment : null;
  const readyExecutionEnvironments = props.environments.filter((e) =>
    isExecutionEnvironmentReady(e),
  );
  const chat = useHomeChat(props.cloud, machine, props.conversation);
  const { state, controller } = chat;
  const activeEdit = editing && editing.key === chat.selectedThreadKey ? editing : null;
  const editingIdx = activeEdit?.index ?? null;
  const editDraft = activeEdit?.draft ?? "";
  const { onConversation, conversation } = props;
  const lastMessageLen = state.messages.at(-1)?.content.length ?? 0;

  // oxlint-disable-next-line hanzo/no-unreasoned-state-sync -- auto-scrolls the transcript container as new messages arrive and stream unless the user scrolled up
  useEffect(() => {
    const el = scrollRef.current;
    if (!el || !stickToBottomRef.current) return;
    if (state.messages.length > 0 && lastMessageLen >= 0) {
      el.scrollTop = el.scrollHeight;
    }
  }, [state.messages.length, lastMessageLen]);

  // oxlint-disable-next-line hanzo/no-unreasoned-state-sync -- listens for the host's hanzo:user-updated event and re-reads the signed-in name from storage
  useEffect(() => {
    const syncName = () => setFirstName(readSignedInFirstName());
    syncName();
    window.addEventListener("hanzo:user-updated", syncName);
    return () => window.removeEventListener("hanzo:user-updated", syncName);
    // oxlint-disable-next-line react/exhaustive-effect-dependencies -- a new cloud session from the host (a sign-in) is when the stored name changes.
  }, [props.cloud]);

  // oxlint-disable-next-line hanzo/no-unreasoned-state-sync -- listens for the host's hanzo:new-chat event to close the picker and start a fresh conversation
  useEffect(() => {
    const onNewChat = () => {
      setPersonaMenuOpen(false);
      setHandoffBlocked(null);
      controller.reset();
    };
    window.addEventListener("hanzo:new-chat", onNewChat);
    return () => window.removeEventListener("hanzo:new-chat", onNewChat);
  }, [controller]);

  // oxlint-disable-next-line hanzo/no-unreasoned-state-sync -- holds a window keydown listener that closes the persona picker on Escape while it is open
  useEffect(() => {
    if (!personaMenuOpen) return;
    const onKey = (e: KeyboardEvent) => {
      if (e.key === "Escape") setPersonaMenuOpen(false);
    };
    window.addEventListener("keydown", onKey);
    return () => window.removeEventListener("keydown", onKey);
  }, [personaMenuOpen]);

  // oxlint-disable-next-line hanzo/no-unreasoned-state-sync -- drives the shared cloud-chat controller to the conversation the host's address names without blocking active background streams
  useEffect(() => {
    const prev = prevConversationRef.current;
    prevConversationRef.current = conversation;
    if (conversation === undefined) return;
    const known = threadFor(state.threads, conversation);
    if (conversation && conversation !== state.threadId && conversation !== state.threadKey) {
      if (known !== null) void controller.openThread(known.key);
      else void controller.open(conversation);
      return;
    }
    if (conversation === null && prev !== null && prev !== undefined) {
      controller.reset();
    }
    // oxlint-disable-next-line react/exhaustive-effect-dependencies -- follows the host's address only.
  }, [conversation]);

  // oxlint-disable-next-line hanzo/no-unreasoned-state-sync -- tells the host's router the controller's new thread so the address follows the conversation
  useEffect(() => {
    const ref = state.threadId ?? state.threadKey;
    if (ref && ref !== conversation && state.messages.length > 0) onConversation?.(ref);
    // oxlint-disable-next-line react/exhaustive-effect-dependencies -- reports a new thread once.
  }, [state.threadId, state.threadKey]);

  const error = state.error
    ? state.error === "offline"
      ? gt("The linked Mac is not reachable.")
      : state.error === "signed-out" || state.error === "unauthorized"
        ? gt("Sign in to chat.")
        : gt("That did not go through. Try again.")
    : null;

  const empty = state.messages.length === 0;
  const greeting = dynamicGreeting(props.mode, firstName, resolve);
  const recommendations = props.mode === "dev" ? DEV_RECOMMENDATIONS : CHAT_RECOMMENDATIONS;

  const sendCloudTurn = async (
    prompt: string,
    attachments: ReadonlyArray<CloudChatAttachment>,
    meta?: HomeComposerSendMeta,
  ): Promise<HomeComposerSendResult> => {
    stickToBottomRef.current = true;
    try {
      const auth = { accessToken: await props.cloud.token(), orgId: props.cloud.org ?? null };
      const prepared = chat.localSelected
        ? { prompt, attachments, turn: {}, uploaded: [], failedUploads: [] }
        : await prepareTurn({
            auth,
            options: { baseUrl: props.cloud.api },
            prompt,
            attachments,
            history: state.messages,
            persona: await chat.personaRecord(),
            say: setPreparing,
          });
      if (prepared.failedUploads.length > 0) {
        return { ok: false, attachmentErrors: prepared.failedUploads };
      }
      const turn = chat.localSelected
        ? {
            ...prepared.turn,
            ...(meta?.dispatchMode ? { dispatchMode: meta.dispatchMode } : {}),
          }
        : {
            ...prepared.turn,
            webSearch: webSearchOn ? ("on" as const) : ("auto" as const),
            ...(meta?.dispatchMode ? { dispatchMode: meta.dispatchMode } : {}),
          };
      // Dispatch into controller without awaiting full SSE stream so the composer unlocks for follow-ups.
      void controller.send(prepared.prompt, prepared.attachments, turn);
      return { ok: true };
    } catch (cause) {
      return {
        ok: false,
        uncertain: true,
        error:
          cause instanceof Error && cause.message.trim() !== ""
            ? cause.message
            : gt("Submission status is uncertain. Check your conversation before retrying."),
      };
    }
  };

  const tryDevHandoff = async (
    target: DevEnvironment | null,
    prompt: string,
    attachments: ReadonlyArray<CloudChatAttachment>,
    meta?: HomeComposerSendMeta,
  ): Promise<HomeComposerSendResult> => {
    const canHandoff = isExecutionEnvironmentReady(target) && props.onHandoff !== undefined;
    if (!canHandoff) {
      const reason =
        target && !target.available
          ? (target.note ?? gt("{label} is currently unavailable.", { label: target.label }))
          : props.onHandoff === undefined
            ? gt("Dev execution handoff is not connected for this destination.")
            : readyExecutionEnvironments.length > 0
              ? gt("Select a ready Dev environment before running this task.")
              : gt("No Dev execution environment is ready yet.");
      setHandoffBlocked({
        prompt,
        attachments,
        meta,
        reason,
        destinationLabel: target?.label ?? null,
      });
      return { ok: false, error: reason };
    }
    try {
      setHandoffBlocked(null);
      await props.onHandoff!(target, prompt, {
        model: state.model,
        effort: state.effort,
        ...(meta?.runtimeMode ? { runtimeMode: meta.runtimeMode } : {}),
      });
      return { ok: true };
    } catch (cause) {
      const reason =
        cause instanceof Error && cause.message.trim() !== ""
          ? cause.message
          : gt("Could not hand off to {label}.", { label: target.label });
      setHandoffBlocked({
        prompt,
        attachments,
        meta,
        reason,
        destinationLabel: target.label,
      });
      return { ok: false, error: reason };
    }
  };

  const sendPrompt = async (
    prompt: string,
    attachments: ReadonlyArray<CloudChatAttachment> = [],
    meta?: HomeComposerSendMeta,
  ): Promise<HomeComposerSendResult> => {
    if (props.mode === "dev" && !chat.localSelected) {
      return tryDevHandoff(selectedEnvironment, prompt, attachments, meta);
    }
    setHandoffBlocked(null);
    return sendCloudTurn(prompt, attachments, meta);
  };

  const handleSend = async (
    rawPrompt: string,
    attachments: ReadonlyArray<CloudChatAttachment> = [],
    meta?: HomeComposerSendMeta,
  ): Promise<HomeComposerSendResult> => {
    const trimmed = rawPrompt.trim();
    if (/^\/private(?:\s|$)/i.test(trimmed)) {
      const rest = trimmed.replace(/^\/private\s*/i, "").trim();
      if (!rest) {
        controller.setGhost(!state.ghost);
        return { ok: true };
      }
      controller.setGhost(true);
      return sendPrompt(rest, attachments, meta);
    }
    if (/^\/persona(?:\s|$)/i.test(trimmed)) {
      const arg = trimmed.replace(/^\/persona\s*/i, "").trim();
      if (!arg) {
        setPersonaMenuOpen((open) => !open);
        return { ok: true };
      }
      if (/^(off|none|clear|reset)$/i.test(arg)) {
        chat.selectPersona(null);
        setPersonaMenuOpen(false);
        return { ok: true };
      }
      const lower = arg.toLowerCase();
      const matched =
        chat.personas.find((p) => p.name.toLowerCase() === lower) ??
        chat.personas.find((p) => p.name.toLowerCase().startsWith(lower));
      if (matched) {
        chat.selectPersona(matched.name);
        setPersonaMenuOpen(false);
      } else {
        setPersonaMenuOpen(true);
      }
      return { ok: true };
    }
    return sendPrompt(rawPrompt, attachments, meta);
  };

  const modelLabelFor = (id: string | undefined): string | null => {
    if (!id) return null;
    const found = state.models.find((m) => m.id === id);
    return found?.label || id;
  };

  const copyMessage = (index: number, text: string) => {
    void navigator.clipboard?.writeText(text).catch(() => undefined);
    setCopiedIdx(index);
    window.setTimeout(() => {
      setCopiedIdx((prev) => (prev === index ? null : prev));
    }, 1800);
  };

  const handleRegenerate = () => {
    stickToBottomRef.current = true;
    void controller.regenerate({
      webSearch: webSearchOn ? "on" : "auto",
    });
  };

  const handleSaveEdit = (index: number) => {
    const next = editDraft.trim();
    if (!next) return;
    setEditing(null);
    stickToBottomRef.current = true;
    void controller.editAndResend(index, next, {
      webSearch: webSearchOn ? "on" : "auto",
    });
  };

  const handleA2UIAction = (event: A2UIActionEvent) => {
    void handleSend(formatA2UIActionMessage(event));
  };

  const composerBlock = (
    <div className="relative mx-auto w-full max-w-3xl px-4">
      {personaMenuOpen ? (
        <div
          data-testid="persona-command-popover"
          className="mb-2 max-h-64 overflow-y-auto rounded-xl border border-border/60 bg-popover p-1.5 shadow-xl"
        >
          <div className="flex items-center justify-between px-2 py-1 text-2xs font-medium text-muted-foreground">
            <span>
              <T>
                Select persona (<Var>/persona</Var>)
              </T>
            </span>
            <button
              type="button"
              aria-label={gt("Close persona picker")}
              onClick={() => setPersonaMenuOpen(false)}
              className="inline-flex size-5 cursor-pointer items-center justify-center rounded-md hover:bg-accent hover:text-foreground"
            >
              <XIcon className="size-3.5" />
            </button>
          </div>
          <button
            type="button"
            onClick={() => {
              chat.selectPersona(null);
              setPersonaMenuOpen(false);
            }}
            className="flex w-full cursor-pointer items-center gap-2 rounded-lg px-2 py-1.5 text-left text-xs text-foreground hover:bg-accent"
          >
            <span>
              <T>No persona</T>
            </span>
            {chat.persona === null ? <CheckIcon className="ml-auto size-3.5" /> : null}
          </button>
          {chat.personas.map((p) => (
            <button
              key={p.name}
              type="button"
              onClick={() => {
                chat.selectPersona(p.name);
                setPersonaMenuOpen(false);
              }}
              className="flex w-full cursor-pointer items-center gap-2 rounded-lg px-2 py-1.5 text-left text-xs text-foreground hover:bg-accent"
            >
              <span className="shrink-0 font-medium">
                {p.emoji ? `${p.emoji} ` : ""}
                {p.name}
              </span>
              {p.description ? (
                <span className="truncate text-2xs text-muted-foreground">{p.description}</span>
              ) : null}
              {p.name === chat.persona ? <CheckIcon className="ml-auto size-3.5 shrink-0" /> : null}
            </button>
          ))}
          {chat.personas.length === 0 ? (
            <div className="px-2 py-2 text-xs text-muted-foreground">
              <T>Sign in to load your personas.</T>
            </div>
          ) : null}
        </div>
      ) : null}
      {state.ghost || chat.persona ? (
        <div className="mb-2 flex flex-wrap items-center gap-1.5">
          {state.ghost ? (
            <div
              data-testid="private-mode-banner"
              className="inline-flex items-center gap-1.5 rounded-full border border-border/70 bg-muted/40 px-2.5 py-1 text-xs text-muted-foreground"
            >
              <LockIcon className="size-3" />
              <span>
                <T>Private mode · nothing saved or recorded</T>
              </span>
              <button
                type="button"
                aria-label={gt("Exit private mode")}
                onClick={() => controller.setGhost(false)}
                className="ml-0.5 inline-flex size-4 cursor-pointer items-center justify-center rounded-full hover:bg-accent hover:text-foreground"
              >
                <XIcon className="size-3" />
              </button>
            </div>
          ) : null}
          {chat.persona ? (
            <div
              data-testid="active-persona-banner"
              className="inline-flex items-center gap-1.5 rounded-full border border-border/70 bg-muted/40 px-2.5 py-1 text-xs text-muted-foreground"
            >
              <UserRoundIcon className="size-3" />
              <span>{chat.persona}</span>
              <button
                type="button"
                aria-label={gt("Clear persona")}
                onClick={() => chat.selectPersona(null)}
                className="ml-0.5 inline-flex size-4 cursor-pointer items-center justify-center rounded-full hover:bg-accent hover:text-foreground"
              >
                <XIcon className="size-3" />
              </button>
            </div>
          ) : null}
        </div>
      ) : null}
      {handoffBlocked ? (
        <div
          role="alert"
          data-testid="dev-handoff-notice"
          className="mb-2 flex flex-col gap-2 rounded-xl border border-border bg-muted/60 px-3 py-2.5 text-xs text-foreground"
        >
          <div className="flex items-start justify-between gap-2">
            <div className="flex flex-col gap-0.5">
              <span className="font-medium">
                {handoffBlocked.destinationLabel
                  ? gt("Dev execution not started on {destination}", {
                      destination: handoffBlocked.destinationLabel,
                    })
                  : gt("Dev execution destination not ready")}
              </span>
              <span className="text-muted-foreground">{handoffBlocked.reason}</span>
            </div>
            <button
              type="button"
              aria-label={gt("Dismiss Dev handoff notice")}
              onClick={() => setHandoffBlocked(null)}
              className="inline-flex size-5 shrink-0 cursor-pointer items-center justify-center rounded-md text-muted-foreground hover:bg-accent hover:text-foreground"
            >
              <XIcon className="size-3.5" />
            </button>
          </div>
          <div className="flex flex-wrap items-center gap-1.5">
            {readyExecutionEnvironments.map((env) => (
              <button
                key={env.id}
                type="button"
                onClick={() => {
                  props.onEnvironment(env.id);
                  void tryDevHandoff(
                    env,
                    handoffBlocked.prompt,
                    handoffBlocked.attachments,
                    handoffBlocked.meta,
                  );
                }}
                className="inline-flex cursor-pointer items-center gap-1 rounded-md border border-border bg-background px-2.5 py-1 text-xs font-medium text-foreground hover:bg-accent"
              >
                {env.kind === "cloud" ? (
                  <CloudIcon className="size-3" />
                ) : (
                  <LaptopIcon className="size-3" />
                )}
                {gt("Run on {label}", { label: env.label })}
              </button>
            ))}
            <button
              type="button"
              onClick={() => {
                void tryDevHandoff(
                  selectedEnvironment,
                  handoffBlocked.prompt,
                  handoffBlocked.attachments,
                  handoffBlocked.meta,
                );
              }}
              className="cursor-pointer rounded-md bg-foreground px-2.5 py-1 text-xs font-medium text-background hover:opacity-90"
            >
              {gt("Retry")}
            </button>
            <button
              type="button"
              onClick={() => {
                const pending = handoffBlocked;
                setHandoffBlocked(null);
                void sendCloudTurn(pending.prompt, pending.attachments, pending.meta);
              }}
              className="cursor-pointer rounded-md px-2.5 py-1 text-xs text-muted-foreground hover:bg-accent hover:text-foreground"
            >
              {gt("Send in Cloud chat instead")}
            </button>
          </div>
        </div>
      ) : null}
      {error ? (
        <p role="alert" className="pb-2 text-sm text-destructive">
          {error}
        </p>
      ) : null}
      <HomeComposer
        models={state.models}
        localModels={state.localModels}
        model={state.model}
        effort={state.effort}
        sending={chat.isSelectedSending}
        disabledReason={null}
        draftTarget={chat.draftTarget}
        queuedTurns={state.queuedTurns}
        onCancelQueuedTurn={(id) => controller.cancelQueuedTurn(id)}
        onSelect={(model, effort) => controller.selectModel(model, effort)}
        onStop={() => controller.abort()}
        preparing={preparing}
        voiceControl={
          <div className="flex items-center gap-1">
            <button
              type="button"
              aria-label={
                webSearchOn
                  ? gt("Web search: On for every message")
                  : gt("Web search: Auto (click to always search)")
              }
              aria-pressed={webSearchOn}
              data-testid="web-search-toggle"
              disabled={chat.isSelectedSending}
              onClick={() => setWebSearchOn((on) => !on)}
              className="inline-flex size-7 cursor-pointer items-center justify-center rounded-md text-muted-foreground transition-colors hover:bg-accent hover:text-foreground aria-pressed:bg-accent aria-pressed:text-foreground"
            >
              <GlobeIcon className="size-4" />
            </button>
            <TalkMode cloud={props.cloud} />
          </div>
        }
        onTogglePrivate={() => controller.setGhost(!state.ghost)}
        onOpenPersona={() => setPersonaMenuOpen((open) => !open)}
        onToggleWebSearch={() => setWebSearchOn((on) => !on)}
        onSend={handleSend}
      />
      {props.mode === "dev" && props.environments.some((e) => e.available) ? (
        <div className="flex items-center gap-2 pt-1.5">
          <EnvironmentChip
            environments={props.environments}
            environment={props.environment}
            onEnvironment={props.onEnvironment}
          />
        </div>
      ) : null}
    </div>
  );

  const localHostInfo =
    typeof window !== "undefined"
      ? ((
          window as unknown as {
            __hanzoLocalHost?: { hostname?: string; origin?: string; online?: boolean };
          }
        ).__hanzoLocalHost ?? null)
      : null;

  const heroDevices: ReadonlyArray<{
    readonly id: string;
    readonly label: string;
    readonly kind: "machine" | "cloud";
    readonly online: boolean;
    readonly active: boolean;
  }> = (() => {
    if (props.environments.length > 0) {
      return props.environments.map((env) => ({
        id: env.id,
        label: env.label,
        kind: env.kind === "cloud" ? "cloud" : "machine",
        online: env.available,
        active: env.id === props.environment,
      }));
    }
    return [
      {
        id: "local",
        label: localHostInfo?.hostname
          ? gt("{hostname} (This device)", { hostname: localHostInfo.hostname })
          : gt("This device"),
        kind: "machine" as const,
        online: Boolean(localHostInfo?.online),
        active: props.environment === "local",
      },
      {
        id: "cloud",
        label: gt("Hanzo Cloud"),
        kind: "cloud" as const,
        online: true,
        active: !props.environment || props.environment === "cloud",
      },
    ];
  })();

  if (empty) {
    return (
      <div
        className={`flex w-full min-h-full min-w-0 flex-1 flex-col items-center justify-center py-8 ${props.className ?? ""}`}
        data-dev-home=""
      >
        <h1 className="mb-5 text-center text-2xl font-medium tracking-tight text-foreground">
          {greeting}
        </h1>
        {composerBlock}
        <div
          data-testid="chat-recommendations"
          className="mx-auto mt-4 flex w-full max-w-3xl flex-wrap items-center justify-center gap-2 px-4"
        >
          {recommendations.map((rec) => (
            <button
              key={rec.label}
              type="button"
              onClick={() => {
                void handleSend(rec.prompt);
              }}
              className="inline-flex h-8 cursor-pointer items-center rounded-full border border-border/70 bg-transparent px-3.5 text-xs text-muted-foreground transition-colors hover:border-foreground/25 hover:bg-accent/50 hover:text-foreground"
            >
              {resolve(rec.label)}
            </button>
          ))}
        </div>
        <div
          data-testid="hero-devices"
          className="mx-auto mt-6 flex w-full max-w-3xl flex-wrap items-center justify-center gap-2 px-4"
        >
          {heroDevices.map((dev) => (
            <button
              key={dev.id}
              type="button"
              onClick={() => props.onEnvironment(dev.id)}
              className={`inline-flex h-8 cursor-pointer items-center gap-2 rounded-full border px-3 text-xs transition-colors ${
                dev.active
                  ? "border-foreground/25 bg-accent/70 text-foreground"
                  : "border-border/60 bg-transparent text-muted-foreground hover:border-foreground/20 hover:bg-accent/40 hover:text-foreground"
              }`}
            >
              {dev.kind === "cloud" ? (
                <CloudIcon className="size-3.5 shrink-0" />
              ) : (
                <LaptopIcon className="size-3.5 shrink-0" />
              )}
              <span>{dev.label}</span>
              <span
                aria-hidden="true"
                className={`size-1.5 rounded-full ${dev.online ? "bg-success" : "bg-muted-foreground/40"}`}
              />
            </button>
          ))}
        </div>
      </div>
    );
  }

  return (
    <div
      className={`flex w-full min-h-0 min-w-0 flex-1 flex-col ${props.className ?? ""}`}
      data-dev-home=""
    >
      <div
        ref={scrollRef}
        onScroll={(e) => {
          const el = e.currentTarget;
          stickToBottomRef.current = el.scrollHeight - el.scrollTop - el.clientHeight < 96;
        }}
        className="min-h-0 flex-1 overflow-y-auto scrollbar-gutter-both"
      >
        <div className="mx-auto flex w-full max-w-3xl flex-col gap-5 px-4 pt-6 pb-10 text-base leading-relaxed text-foreground">
          {state.messages.map((m, i) => {
            const isLastAssistant = m.role === "assistant" && i === state.messages.length - 1;
            const userText =
              m.role === "user"
                ? said(m.content).text ||
                  said(m.content)
                    .carried?.attached.map((f) => f.name)
                    .join(", ") ||
                  ""
                : "";
            const badge = m.role === "assistant" ? modelLabelFor(state.messageModels[i]) : null;
            return (
              <div
                // oxlint-disable-next-line react/no-array-index-key -- turns carry no id and a conversation only appends them, so a turn keeps its position
                key={i}
                className={
                  m.role === "user"
                    ? "group flex flex-col items-end gap-1"
                    : "group flex flex-col gap-1.5"
                }
              >
                {m.role === "user" ? (
                  editingIdx === i ? (
                    <div className="w-full max-w-xl rounded-xl border border-border bg-card p-3">
                      <textarea
                        value={editDraft}
                        onChange={(e) =>
                          setEditing({
                            key: chat.selectedThreadKey,
                            index: i,
                            draft: e.target.value,
                          })
                        }
                        rows={3}
                        className="w-full resize-y bg-transparent text-sm text-foreground outline-none"
                      />
                      <div className="mt-2 flex justify-end gap-2">
                        <button
                          type="button"
                          onClick={() => {
                            setEditing(null);
                          }}
                          className="rounded-md px-2.5 py-1 text-xs text-muted-foreground hover:bg-accent hover:text-foreground"
                        >
                          <T>Cancel</T>
                        </button>
                        <button
                          type="button"
                          onClick={() => handleSaveEdit(i)}
                          className="rounded-md bg-foreground px-2.5 py-1 text-xs font-medium text-background hover:opacity-90"
                        >
                          <T>Save & send</T>
                        </button>
                      </div>
                    </div>
                  ) : (
                    <div
                      data-user-message-bubble=""
                      className="max-w-[85%] break-words rounded-xl bg-accent px-4 py-2 text-foreground"
                    >
                      {userText}
                    </div>
                  )
                ) : (
                  <ChatMarkdown
                    text={m.content}
                    cwd={undefined}
                    isStreaming={isLastAssistant && chat.isSelectedSending}
                    onA2UIAction={handleA2UIAction}
                  />
                )}
                {editingIdx !== i && (!chat.isSelectedSending || !isLastAssistant) ? (
                  <div
                    className={`flex items-center gap-1.5 text-xs text-muted-foreground ${
                      m.role === "user"
                        ? "opacity-0 transition-opacity group-hover:opacity-100 focus-within:opacity-100"
                        : "opacity-80 transition-opacity group-hover:opacity-100"
                    }`}
                  >
                    {badge ? (
                      <span className="mr-1 font-medium text-muted-foreground">{badge}</span>
                    ) : null}
                    <button
                      type="button"
                      aria-label={copiedIdx === i ? gt("Copied") : gt("Copy message")}
                      onClick={() => copyMessage(i, m.role === "user" ? userText : m.content)}
                      className="inline-flex size-6 cursor-pointer items-center justify-center rounded-md hover:bg-accent hover:text-foreground"
                    >
                      {copiedIdx === i ? (
                        <CheckIcon className="size-3.5" />
                      ) : (
                        <CopyIcon className="size-3.5" />
                      )}
                    </button>
                    {m.role === "user" && !chat.isSelectedSending ? (
                      <button
                        type="button"
                        aria-label={gt("Edit message")}
                        onClick={() => {
                          setEditing({
                            key: chat.selectedThreadKey,
                            index: i,
                            draft: userText,
                          });
                        }}
                        className="inline-flex size-6 cursor-pointer items-center justify-center rounded-md hover:bg-accent hover:text-foreground"
                      >
                        <PencilIcon className="size-3.5" />
                      </button>
                    ) : null}
                    {isLastAssistant && !chat.isSelectedSending ? (
                      <button
                        type="button"
                        aria-label={gt("Regenerate reply")}
                        onClick={handleRegenerate}
                        className="inline-flex size-6 cursor-pointer items-center justify-center rounded-md hover:bg-accent hover:text-foreground"
                      >
                        <RotateCcwIcon className="size-3.5" />
                      </button>
                    ) : null}
                  </div>
                ) : null}
              </div>
            );
          })}
        </div>
      </div>
      <div className="pb-4">{composerBlock}</div>
    </div>
  );
}

/**
 * The composer-first surface for /dev and /chat. It runs with no environment: a turn in Cloud is a
 * chat completion on the person's account, saved to their cloud conversations; a turn on a linked
 * Mac's local model goes to that Mac; a Dev turn on a ready execution environment is handed to the
 * host without silently falling back to ordinary cloud chat.
 */
export function DevHome(props: DevHomeProps): ReactNode {
  const [loaded, setLoaded] = useState(false);
  // oxlint-disable-next-line hanzo/no-unreasoned-state-sync -- starts GT and waits for the locale catalog before drawing Home
  useEffect(() => {
    void ensure().then(() => setLoaded(true));
  }, []);
  if (!loaded) return null;
  return (
    <I18nProvider>
      <AppAtomRegistryProvider>
        <Home {...props} />
      </AppAtomRegistryProvider>
    </I18nProvider>
  );
}
