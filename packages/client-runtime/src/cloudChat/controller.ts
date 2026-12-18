// @effect-diagnostics globalDate:off globalRandom:off -- Cloud chat is a plain promise client shared with React Native and the browser; it has no Effect runtime.
import {
  CloudChatError,
  DEFAULT_MODEL_ID,
  FALLBACK_MODELS,
  listChatModels,
  pickDefaultModel,
  recordTurns,
  streamChatReply,
  type CloudChatAttachment,
  type CloudChatAuth,
  type CloudChatErrorKind,
  type CloudChatMessage,
  type CloudChatModel,
  type CloudChatOptions,
  type WebSearchMode,
} from "./api.ts";
import { loadChatThread } from "./chatThreads.ts";
import {
  isLocalChatSlug,
  localChatModelId,
  type LocalChatHost,
  type LocalChatModel,
} from "./local.ts";
import {
  deleteRemoteThread,
  listRemoteThreads,
  mergeThreads,
  patchRemoteThread,
  readRemoteThread,
  summaryOf,
  threadTitle,
  type StoredThread,
  type ThreadStore,
  type ThreadSummary,
} from "./threads.ts";
import { settleMessages, settleReply, shownWhileStreaming } from "./toolText.ts";

export type ThreadSync = "local" | "synced";

export type CloudChatDispatchMode = "auto" | "queue" | "steer";

export interface CloudChatQueuedTurn {
  readonly id: string;
  readonly prompt: string;
  readonly attachments: ReadonlyArray<CloudChatAttachment>;
  readonly turn: CloudChatTurn;
  readonly mode: CloudChatDispatchMode;
}

export interface CloudChatState {
  readonly messages: ReadonlyArray<CloudChatMessage>;
  /** Model id that produced each assistant message, keyed by message index. */
  readonly messageModels: Readonly<Record<number, string>>;
  readonly models: ReadonlyArray<CloudChatModel>;
  readonly model: string;
  /** The linked Mac's models, as last listed; empty until it has answered. */
  readonly localModels: ReadonlyArray<LocalChatModel>;
  /** Whether the linked Mac is connected: local models can only be chosen and used while it is. */
  readonly macOnline: boolean;
  /** Reasoning effort chosen for the model; null leaves it to the router. */
  readonly effort: string | null;
  /** The hanzo.app thread id, once the remote store has accepted the thread. */
  readonly threadId: string | null;
  /** Device key of the open thread; null before the first message. */
  readonly threadKey: string | null;
  /** Every known thread, newest first: device copies merged with the remote list. */
  readonly threads: ReadonlyArray<ThreadSummary>;
  /** `local` until the hanzo.app thread store accepts the turns; chat works either way. */
  readonly sync: ThreadSync;
  readonly sending: boolean;
  readonly error: CloudChatErrorKind | null;
  /** Private chat: the open conversation is kept in memory only, never saved, listed or recorded. */
  readonly ghost: boolean;
  /** Follow-up turns queued FIFO on the currently selected thread. */
  readonly queuedTurns: ReadonlyArray<CloudChatQueuedTurn>;
  /** Keys of all threads with an active streaming/in-flight turn (including background threads). */
  readonly activeThreadKeys: ReadonlyArray<string>;
}

/** What shapes one turn beyond its words: a persona's instructions, pinned model, web search mode, and active-turn dispatch mode. */
export interface CloudChatTurn {
  readonly system?: string | undefined;
  readonly model?: string | undefined;
  readonly webSearch?: WebSearchMode | undefined;
  /** How a turn submitted while this thread is already streaming should behave (`queue` FIFO by default, or `steer` to interrupt and take over). */
  readonly dispatchMode?: CloudChatDispatchMode | undefined;
}

export interface CloudChatController {
  getState(): CloudChatState;
  subscribe(listener: () => void): () => void;
  loadModels(): Promise<void>;
  /** Asks the linked Mac for its models; with no Mac connected, local models are offline. */
  loadLocalModels(): Promise<void>;
  selectModel(id: string, effort?: string | null): void;
  /** Attachments ride this request and later ones of the open thread; threads store text only. */
  send(
    prompt: string,
    attachments?: ReadonlyArray<CloudChatAttachment>,
    turn?: CloudChatTurn,
  ): Promise<void>;
  /** Stops an in-flight streaming reply on the selected (or specified) thread cleanly without marking an error. */
  abort(key?: string): void;
  /** Removes a pending queued follow-up turn by id without affecting the active stream. */
  cancelQueuedTurn(id: string): void;
  /** Regenerates the most recent assistant reply using the current model and settings. */
  regenerate(turn?: CloudChatTurn): Promise<void>;
  /** Replaces the user message at `index`, trims subsequent turns, and sends again. */
  editAndResend(index: number, prompt: string, turn?: CloudChatTurn): Promise<void>;
  /** Reads the device copies, then the remote list, into `state.threads`. */
  loadThreads(): Promise<void>;
  openThread(key: string): Promise<void>;
  /** Opens a saved hanzo.app thread by its backend id. */
  open(threadId: string): Promise<void>;
  /** Rename, pin and delete keep a device copy; delete also asks the remote store, best effort. */
  renameThread(key: string, title: string): Promise<void>;
  pinThread(key: string, pinned: boolean): Promise<void>;
  deleteThread(key: string): Promise<void>;
  /** Private chat on or off for the open conversation; a ghost turn is never saved to the device or the cloud. */
  setGhost(on: boolean): void;
  /** A new, empty conversation (a normal one: ghost is off). Background streams continue owned by their originating threads. */
  reset(): void;
}

interface PendingQueueEntry {
  readonly id: string;
  readonly prompt: string;
  readonly attachments: ReadonlyArray<CloudChatAttachment>;
  readonly turn: CloudChatTurn;
  readonly mode: CloudChatDispatchMode;
  readonly resolve: () => void;
}

interface ThreadSession {
  readonly key: string;
  remoteId: string | null;
  messages: CloudChatMessage[];
  messageModels: Record<number, string>;
  attached: Map<number, ReadonlyArray<CloudChatAttachment>>;
  synced: number;
  sync: ThreadSync;
  ghost: boolean;
  sending: boolean;
  error: CloudChatErrorKind | null;
  activeAbort: AbortController | null;
  /** True when the active stream was aborted specifically so a steering turn takes over immediately. */
  steeredAbort: boolean;
  queue: PendingQueueEntry[];
  /** Serializes remote `recordTurns` persistence for this thread so turn N+1 never overlaps or races turn N. */
  syncChain: Promise<void>;
  deleted: boolean;
}

const EMPTY_MESSAGES: ReadonlyArray<CloudChatMessage> = [];
const EMPTY_MESSAGE_MODELS: Readonly<Record<number, string>> = {};
const EMPTY_QUEUED: ReadonlyArray<CloudChatQueuedTurn> = [];

/**
 * Multi-thread cloud chat controller. Each thread owns its own messages, streaming lifecycle,
 * FIFO follow-up queue, and serialized persistence chain, separate from which thread is currently
 * selected for viewing.
 */
export function createCloudChatController(input: {
  readonly getAuth: () => Promise<CloudChatAuth>;
  readonly options?: CloudChatOptions;
  /** Device copy of threads: a thread survives restart when sync fails. */
  readonly store?: ThreadStore;
  /** The linked Mac, or null while it is not connected. Local models are served only by it. */
  readonly local?: () => LocalChatHost | null;
  readonly createKey?: () => string;
  readonly now?: () => number;
}): CloudChatController {
  const createKey =
    input.createKey ??
    (() => `t-${Date.now().toString(36)}${Math.random().toString(36).slice(2, 10)}`);
  const now = input.now ?? Date.now;

  const hasLocalFetchBridge = () =>
    typeof window !== "undefined" &&
    Boolean(
      (window as unknown as { __HANZO_LOCAL_FETCH_INSTALLED__?: boolean })
        .__HANZO_LOCAL_FETCH_INSTALLED__,
    );

  const readStoredString = (key: string): string | null => {
    try {
      if (typeof window === "undefined" || !window.localStorage) return null;
      return window.localStorage.getItem(key)?.trim() || null;
    } catch {
      return null;
    }
  };

  const persistedModel = readStoredString("hanzo.chat.lastModel");
  const persistedEffort = readStoredString("hanzo.chat.effort");

  let models: ReadonlyArray<CloudChatModel> = FALLBACK_MODELS;
  let localModels: ReadonlyArray<LocalChatModel> = [];
  let macOnline = false;
  let model = persistedModel ?? DEFAULT_MODEL_ID;
  let effort: string | null = persistedEffort;
  let threads: ReadonlyArray<ThreadSummary> = [];
  let modelChosen = persistedModel !== null;

  /** Currently viewed thread key; null represents a fresh unsent draft. */
  let selectedKey: string | null = null;
  /** Private mode toggle while on a fresh unsent draft (selectedKey === null). */
  let draftGhost = false;
  /** Error shown while on a fresh unsent draft (e.g. failed open before any thread loaded). */
  let draftError: CloudChatErrorKind | null = null;
  /** Monotonic counter invalidating stale async navigation loads. */
  let navigationSeq = 0;
  let queueSeq = 0;

  /** Live per-thread state & execution ownership. */
  const sessions = new Map<string, ThreadSession>();
  /** Serialized device ThreadStore writes so concurrent threads never race persistence. */
  let writes: Promise<void> = Promise.resolve();
  /** Remote ids the user deleted: hidden even if the remote store still lists them. */
  const deleted = new Set<string>();
  const listeners = new Set<() => void>();

  const makeSession = (
    key: string,
    overrides: Partial<{
      readonly remoteId: string | null;
      readonly messages: ReadonlyArray<CloudChatMessage>;
      readonly synced: number;
      readonly sync: ThreadSync;
      readonly ghost: boolean;
    }> = {},
  ): ThreadSession => ({
    key,
    remoteId: overrides.remoteId ?? null,
    messages: overrides.messages ? settleMessages(overrides.messages) : [],
    messageModels: {},
    attached: new Map(),
    synced: overrides.synced ?? 0,
    sync: overrides.sync ?? "local",
    ghost: overrides.ghost ?? false,
    sending: false,
    error: null,
    activeAbort: null,
    steeredAbort: false,
    queue: [],
    syncChain: Promise.resolve(),
    deleted: false,
  });

  const buildState = (): CloudChatState => {
    const active = selectedKey !== null ? (sessions.get(selectedKey) ?? null) : null;
    const activeThreadKeys: string[] = [];
    for (const session of sessions.values()) {
      if (session.sending) activeThreadKeys.push(session.key);
    }
    return {
      messages: active ? active.messages : EMPTY_MESSAGES,
      messageModels: active ? active.messageModels : EMPTY_MESSAGE_MODELS,
      models,
      model,
      localModels,
      macOnline,
      effort,
      threadId: active ? active.remoteId : null,
      threadKey: active ? active.key : null,
      threads,
      sync: active ? active.sync : "local",
      sending: active ? active.sending : false,
      error: active ? active.error : draftError,
      ghost: active ? active.ghost : draftGhost,
      queuedTurns: active
        ? active.queue.map(({ id, prompt, attachments, turn, mode }) => ({
            id,
            prompt,
            attachments,
            turn,
            mode,
          }))
        : EMPTY_QUEUED,
      activeThreadKeys,
    };
  };

  let state: CloudChatState = buildState();
  const emit = () => {
    state = buildState();
    for (const listener of listeners) listener();
  };

  const ownerOf = (auth: CloudChatAuth) => auth.userId ?? "anonymous";

  const sortThreads = (list: ReadonlyArray<ThreadSummary>): ReadonlyArray<ThreadSummary> =>
    [...list].sort((a, b) => Number(b.pinned) - Number(a.pinned) || b.updatedAt - a.updatedAt);

  /** Saves one thread to the device and updates the thread list; never reads `selectedKey`. */
  const persistSession = (session: ThreadSession, auth: CloudChatAuth) => {
    if (session.ghost || session.deleted || session.messages.length === 0) return;
    const last = session.messages.at(-1);
    const settled =
      last?.role === "assistant" && last.content === ""
        ? session.messages.slice(0, -1)
        : session.messages;
    const current = threads.find((entry) => entry.key === session.key);
    const thread: StoredThread = {
      key: session.key,
      remoteId: session.remoteId,
      title: threadTitle(session.messages),
      updatedAt: now(),
      messages: settled,
      synced: session.synced,
      pinned: current?.pinned === true,
      renamed: current?.renamed === true,
      flagsSynced: current?.flagsPending !== true,
      ...(current?.renamed === true ? { title: current.title } : {}),
    };
    const others = threads.filter((entry) => entry.key !== session.key);
    threads = sortThreads([summaryOf(thread), ...others]);
    emit();
    const { store } = input;
    if (store === undefined) return;
    writes = writes.then(() => store.save(ownerOf(auth), thread)).catch(() => undefined);
  };

  /** Writes a thread's flags onto its device copy, creating a message-less stub for a remote one. */
  const save = async (
    auth: CloudChatAuth,
    key: string,
    entry: ThreadSummary,
    flags: Partial<StoredThread>,
  ) => {
    const { store } = input;
    if (store === undefined) return;
    writes = writes
      .then(async () => {
        const existing = (await store.load(ownerOf(auth)).catch(() => [])).find(
          (t) => t.key === key,
        );
        const base: StoredThread = existing ?? {
          key,
          remoteId: entry.remoteId,
          title: entry.title,
          updatedAt: entry.updatedAt,
          messages: [],
          synced: 0,
        };
        await store.save(ownerOf(auth), { ...base, ...flags });
      })
      .catch(() => undefined);
    await writes;
  };

  /** Marks a thread's rename/pin as sent, on screen and on the device copy. */
  const markFlagsSynced = async (auth: CloudChatAuth, key: string) => {
    const entry = threads.find((thread) => thread.key === key);
    if (entry === undefined) return;
    threads = threads.map((thread) =>
      thread.key === key ? { ...thread, flagsPending: false } : thread,
    );
    emit();
    await save(auth, key, entry, { flagsSynced: true });
  };

  /** Sends a thread's current title (if the user renamed it) and pin to the remote store. */
  const sendFlags = async (auth: CloudChatAuth, entry: ThreadSummary) => {
    if (entry.remoteId === null) return;
    const sent = await patchRemoteThread(
      auth,
      entry.remoteId,
      { ...(entry.renamed ? { title: entry.title } : {}), pinned: entry.pinned },
      input.options,
    );
    if (sent) await markFlagsSynced(auth, entry.key);
  };

  const patch = async (
    key: string,
    flags: { title?: string; pinned?: boolean; renamed?: boolean },
  ) => {
    const entry = threads.find((thread) => thread.key === key);
    if (entry === undefined) return;
    const next = { ...entry, ...flags, flagsPending: true };
    threads = sortThreads(threads.map((thread) => (thread.key === key ? next : thread)));
    emit();
    const auth = await input.getAuth().catch(() => ({ accessToken: null }) as CloudChatAuth);
    await save(auth, key, entry, { ...flags, flagsSynced: false });
    await sendFlags(auth, next);
  };

  const pruneMessageModels = (
    currentModels: Readonly<Record<number, string>>,
    fromIndex: number,
  ): Record<number, string> => {
    const next: Record<number, string> = {};
    for (const [key, value] of Object.entries(currentModels)) {
      const idx = Number(key);
      if (idx < fromIndex) next[idx] = value;
    }
    return next;
  };

  const kindOf = (cause: unknown): CloudChatErrorKind =>
    cause instanceof CloudChatError ? cause.kind : "failed";

  const clearSessionQueue = (session: ThreadSession) => {
    if (session.queue.length === 0) return;
    const pending = session.queue.splice(0, session.queue.length);
    for (const entry of pending) entry.resolve();
  };

  /** Serializes remote persistence for one thread so concurrent or back-to-back turns never overlap. */
  const enqueueRemoteSync = (
    session: ThreadSession,
    authSnapshot: CloudChatAuth,
    completedMessages: ReadonlyArray<CloudChatMessage>,
  ): Promise<void> => {
    if (session.ghost || session.deleted) return Promise.resolve();
    const task = session.syncChain.then(async () => {
      if (session.ghost || session.deleted) return;
      const slice = completedMessages.slice(session.synced);
      if (slice.length === 0) return;
      const latestAuth = await input.getAuth().catch(() => ({ accessToken: null }));
      if (session.ghost || session.deleted) return;
      const threadId = await recordTurns({
        auth: latestAuth,
        threadId: session.remoteId,
        messages: slice,
        options: input.options,
      });
      if (session.ghost || session.deleted) return;
      if (threadId !== null) {
        session.remoteId = threadId;
        session.synced = Math.max(session.synced, completedMessages.length);
        session.sync = "synced";
      } else {
        session.sync = "local";
      }
      persistSession(session, authSnapshot);
      emit();
    });
    session.syncChain = task.catch(() => undefined);
    return session.syncChain;
  };

  const findLiveSession = (idOrKey: string): ThreadSession | null => {
    const direct = sessions.get(idOrKey);
    if (direct !== undefined && !direct.deleted) return direct;
    for (const session of sessions.values()) {
      if (!session.deleted && session.remoteId === idOrKey) return session;
    }
    return null;
  };

  const drainNext = (session: ThreadSession): void => {
    if (session.deleted || session.queue.length === 0) {
      session.sending = false;
      emit();
      return;
    }
    const next = session.queue.shift()!;
    void executeTurn(session, next.prompt, next.attachments, next.turn).finally(next.resolve);
  };

  const executeTurn = async (
    session: ThreadSession,
    text: string,
    attachments: ReadonlyArray<CloudChatAttachment>,
    turn: CloudChatTurn,
  ): Promise<void> => {
    const user: CloudChatMessage = { role: "user", content: text };
    const history = [...session.messages, user];
    if (attachments.length > 0) session.attached.set(session.messages.length, attachments);
    const request = history.map((message, index) => {
      const files = session.attached.get(index);
      return files === undefined ? message : { ...message, attachments: files };
    });
    const resolvedModel = turn.model ?? model;
    const resolvedEffort = effort;
    const assistantIndex = history.length;
    const nextMessageModels = { ...session.messageModels, [assistantIndex]: resolvedModel };
    const abortController = new AbortController();
    session.activeAbort = abortController;
    session.steeredAbort = false;
    session.messages = [...history, { role: "assistant", content: "" }];
    session.messageModels = nextMessageModels;
    session.sending = true;
    session.error = null;
    emit();

    let reply = "";
    let auth: CloudChatAuth = { accessToken: null };
    const onLocal = isLocalChatSlug(resolvedModel);
    const onDelta = (chunk: string) => {
      if (abortController.signal.aborted || session.deleted) return;
      reply += chunk;
      // A tool call the model writes as text is held back while it streams (toolText.ts).
      session.messages = [...history, { role: "assistant", content: shownWhileStreaming(reply) }];
      emit();
    };
    try {
      auth = await input.getAuth();
      if (abortController.signal.aborted) {
        const abortedErr = new Error("Aborted");
        abortedErr.name = "AbortError";
        throw abortedErr;
      }
      persistSession(session, auth);
      if (onLocal) {
        const host = input.local?.() ?? null;
        if (host !== null) {
          reply = await host.stream({
            model: localChatModelId(resolvedModel),
            messages: request,
            onDelta,
            signal: abortController.signal,
          });
        } else if (hasLocalFetchBridge()) {
          reply = await streamChatReply({
            auth,
            model: resolvedModel,
            effort: resolvedEffort,
            system: turn.system,
            webSearch: "off",
            messages: request,
            signal: abortController.signal,
            options: input.options,
            onDelta,
          });
        } else {
          macOnline = false;
          emit();
          throw new CloudChatError("offline", "The Mac is not connected");
        }
      } else {
        reply = await streamChatReply({
          auth,
          model: resolvedModel,
          effort: resolvedEffort,
          system: turn.system,
          webSearch: turn.webSearch,
          messages: request,
          signal: abortController.signal,
          options: input.options,
          onDelta,
        });
      }
    } catch (cause) {
      const aborted =
        abortController.signal.aborted || (cause instanceof Error && cause.name === "AbortError");
      if (session.activeAbort === abortController) session.activeAbort = null;
      const wasSteered = aborted && session.steeredAbort;
      session.steeredAbort = false;
      // A reply cut short keeps what was shown of it: never half a tool call written as text.
      reply = shownWhileStreaming(reply);
      session.messages =
        reply === "" ? history : [...history, { role: "assistant", content: reply }];
      if (reply === "") {
        session.messageModels = pruneMessageModels(session.messageModels, assistantIndex);
      }
      session.error = aborted ? null : kindOf(cause);
      persistSession(session, auth);
      if (session.deleted) {
        session.sending = false;
        clearSessionQueue(session);
        emit();
        return;
      }
      if (wasSteered && session.queue.length > 0) {
        drainNext(session);
        return;
      }
      clearSessionQueue(session);
      session.sending = false;
      emit();
      return;
    }

    if (session.activeAbort === abortController) session.activeAbort = null;
    session.steeredAbort = false;
    const answer: CloudChatMessage = { role: "assistant", content: settleReply(reply) };
    const all = [...history, answer];
    session.messages = all;
    session.messageModels = nextMessageModels;
    persistSession(session, auth);

    const syncPromise =
      onLocal || session.ghost || session.deleted
        ? Promise.resolve()
        : enqueueRemoteSync(session, auth, all);

    if (!session.deleted && session.queue.length > 0) {
      // Drain the next FIFO follow-up immediately; its remote sync chains onto session.syncChain.
      drainNext(session);
      await syncPromise;
      return;
    }

    session.sending = false;
    emit();
    await syncPromise;
  };

  return {
    getState: () => state,
    subscribe(listener) {
      listeners.add(listener);
      return () => void listeners.delete(listener);
    },
    async loadModels() {
      try {
        models = await listChatModels(await input.getAuth(), input.options);
        if (!modelChosen) model = pickDefaultModel(models);
        emit();
      } catch {
        // The known live set stays; sending reports sign-in problems itself.
      }
    },
    async loadLocalModels() {
      const host = input.local?.() ?? null;
      if (host === null) {
        macOnline = false;
        emit();
        return;
      }
      try {
        localModels = await host.models();
        macOnline = true;
        emit();
      } catch {
        macOnline = false;
        emit();
      }
    },
    selectModel(id, nextEffort = null) {
      // A local model is chosen only while the Mac or desktop local bridge is there; the choice never falls back to cloud.
      if (isLocalChatSlug(id) && input.local?.() == null && !hasLocalFetchBridge()) return;
      modelChosen = true;
      model = id;
      effort = nextEffort;
      try {
        if (typeof window !== "undefined" && window.localStorage) {
          window.localStorage.setItem("hanzo.chat.lastModel", id);
          if (nextEffort) {
            window.localStorage.setItem("hanzo.chat.effort", String(nextEffort));
          } else {
            window.localStorage.removeItem("hanzo.chat.effort");
          }
        }
      } catch {
        // ignore storage errors
      }
      emit();
    },
    async send(prompt, attachments = [], turn = {}) {
      const text = prompt.trim();
      if (text === "" && attachments.length === 0) return;

      let session: ThreadSession;
      if (selectedKey !== null) {
        const existing = sessions.get(selectedKey);
        if (existing && !existing.deleted) {
          session = existing;
        } else {
          session = makeSession(selectedKey, { ghost: draftGhost });
          sessions.set(selectedKey, session);
        }
      } else {
        const key = createKey();
        session = makeSession(key, { ghost: draftGhost });
        sessions.set(key, session);
        selectedKey = key;
        draftGhost = false;
        draftError = null;
        ++navigationSeq;
      }

      if (session.sending) {
        const mode: CloudChatDispatchMode = turn.dispatchMode === "steer" ? "steer" : "queue";
        return new Promise<void>((resolve) => {
          const entry: PendingQueueEntry = {
            id: `q-${++queueSeq}`,
            prompt: text,
            attachments,
            turn,
            mode,
            resolve,
          };
          if (mode === "steer") {
            session.queue.unshift(entry);
            session.steeredAbort = true;
            const current = session.activeAbort;
            if (current && !current.signal.aborted) {
              current.abort();
            }
          } else {
            session.queue.push(entry);
          }
          emit();
        });
      }

      await executeTurn(session, text, attachments, turn);
    },
    abort(key) {
      const targetKey = key ?? selectedKey;
      if (targetKey === null) return;
      const session = sessions.get(targetKey);
      if (!session) return;
      session.steeredAbort = false;
      clearSessionQueue(session);
      const current = session.activeAbort;
      session.activeAbort = null;
      if (current && !current.signal.aborted) {
        current.abort();
      }
      emit();
    },
    cancelQueuedTurn(id) {
      for (const session of sessions.values()) {
        const index = session.queue.findIndex((entry) => entry.id === id);
        if (index < 0) continue;
        const [removed] = session.queue.splice(index, 1);
        removed?.resolve();
        emit();
        return;
      }
    },
    async regenerate(turn = {}) {
      if (selectedKey === null) return;
      const session = sessions.get(selectedKey);
      if (!session || session.sending) return;
      let lastUserIndex = -1;
      for (let i = session.messages.length - 1; i >= 0; i--) {
        if (session.messages[i]?.role === "user") {
          lastUserIndex = i;
          break;
        }
      }
      if (lastUserIndex < 0) return;
      const lastUser = session.messages[lastUserIndex];
      if (!lastUser) return;
      const priorAttachments = session.attached.get(lastUserIndex) ?? [];
      for (const idx of session.attached.keys()) {
        if (idx >= lastUserIndex) session.attached.delete(idx);
      }
      session.synced = Math.min(session.synced, lastUserIndex);
      session.messages = session.messages.slice(0, lastUserIndex);
      session.messageModels = pruneMessageModels(session.messageModels, lastUserIndex);
      session.error = null;
      emit();
      await executeTurn(session, lastUser.content, priorAttachments, turn);
    },
    async editAndResend(index, prompt, turn = {}) {
      const text = prompt.trim();
      if (selectedKey === null || text === "") return;
      const session = sessions.get(selectedKey);
      if (!session || session.sending || index < 0 || index >= session.messages.length) return;
      if (session.messages[index]?.role !== "user") return;
      const priorAttachments = session.attached.get(index) ?? [];
      for (const idx of session.attached.keys()) {
        if (idx >= index) session.attached.delete(idx);
      }
      session.synced = Math.min(session.synced, index);
      session.messages = session.messages.slice(0, index);
      session.messageModels = pruneMessageModels(session.messageModels, index);
      session.error = null;
      emit();
      await executeTurn(session, text, priorAttachments, turn);
    },
    async loadThreads() {
      const auth = await input.getAuth().catch(() => ({ accessToken: null }) as CloudChatAuth);
      const stored = (await input.store?.load(ownerOf(auth)).catch(() => [])) ?? [];
      for (const thread of stored)
        if (thread.deleted === true && thread.remoteId !== null) deleted.add(thread.remoteId);
      const local = stored.filter((thread) => thread.deleted !== true).map(summaryOf);
      threads = mergeThreads(
        local,
        threads.filter((entry) => entry.local),
      );
      emit();
      const remote = (await listRemoteThreads(auth, input.options)).filter(
        (entry) => entry.remoteId === null || !deleted.has(entry.remoteId),
      );
      threads = mergeThreads(threads, remote);
      emit();
      // A rename or pin that never reached the remote store (offline, or made before edits were
      // sent) goes now; until it lands it keeps winning over the remote copy.
      await Promise.all(
        threads
          .filter((entry) => entry.flagsPending === true && entry.remoteId !== null)
          .map((entry) => sendFlags(auth, entry)),
      );
    },
    async open(threadId) {
      const nav = ++navigationSeq;
      const live = findLiveSession(threadId);
      if (live !== null && (live.sending || live.messages.length > 0 || live.queue.length > 0)) {
        selectedKey = live.key;
        draftGhost = false;
        draftError = null;
        emit();
        return;
      }
      const auth = await input.getAuth().catch(() => ({ accessToken: null }) as CloudChatAuth);
      if (nav !== navigationSeq) return;
      const localList = (await input.store?.load(ownerOf(auth)).catch(() => [])) ?? [];
      if (nav !== navigationSeq) return;
      const stored =
        localList.find((t) => t.key === threadId || t.remoteId === threadId) ?? null;
      if (stored !== null && stored.messages.length > 0) {
        const session = makeSession(stored.key, {
          remoteId: stored.remoteId,
          messages: stored.messages,
          synced: stored.synced,
          sync: stored.remoteId ? "synced" : "local",
          ghost: false,
        });
        sessions.set(stored.key, session);
        selectedKey = stored.key;
        draftGhost = false;
        draftError = null;
        emit();
        return;
      }
      // Client-local thread keys (`t-<base36>`, `local-*`) are never backend conversation IDs.
      if (/^(?:local-|t-[a-z0-9]{10,}$)/i.test(threadId)) {
        selectedKey = null;
        draftGhost = false;
        draftError = null;
        emit();
        return;
      }
      try {
        const messages = await loadChatThread(auth, threadId, input.options);
        if (nav !== navigationSeq) return;
        const alreadyLive = findLiveSession(threadId);
        if (
          alreadyLive !== null &&
          (alreadyLive.sending || alreadyLive.messages.length > 0 || alreadyLive.queue.length > 0)
        ) {
          selectedKey = alreadyLive.key;
          draftGhost = false;
          draftError = null;
          emit();
          return;
        }
        const summary = threads.find(
          (entry) => entry.remoteId === threadId || entry.key === threadId,
        );
        const key = summary?.key ?? threadId;
        const session = makeSession(key, {
          remoteId: threadId,
          messages,
          synced: messages.length,
          sync: "synced",
          ghost: false,
        });
        sessions.set(key, session);
        selectedKey = key;
        draftGhost = false;
        draftError = null;
        emit();
      } catch (cause) {
        if (nav !== navigationSeq) return;
        const kind = kindOf(cause);
        if (kind === "unavailable") {
          selectedKey = null;
          draftGhost = false;
          draftError = null;
          emit();
          return;
        }
        if (selectedKey !== null) {
          const current = sessions.get(selectedKey);
          if (current) {
            current.error = kind;
            emit();
            return;
          }
        }
        draftError = kind;
        emit();
      }
    },
    async openThread(key) {
      const nav = ++navigationSeq;
      const live = findLiveSession(key);
      if (live !== null && (live.sending || live.messages.length > 0 || live.queue.length > 0)) {
        selectedKey = live.key;
        draftGhost = false;
        draftError = null;
        emit();
        return;
      }
      const auth = await input.getAuth().catch(() => ({ accessToken: null }) as CloudChatAuth);
      if (nav !== navigationSeq) return;
      const entry = threads.find((thread) => thread.key === key || thread.remoteId === key);
      if (entry === undefined) return;
      const liveByEntry = findLiveSession(entry.key);
      if (
        liveByEntry !== null &&
        (liveByEntry.sending || liveByEntry.messages.length > 0 || liveByEntry.queue.length > 0)
      ) {
        selectedKey = liveByEntry.key;
        draftGhost = false;
        draftError = null;
        emit();
        return;
      }
      const stored = entry.local
        ? ((await input.store?.load(ownerOf(auth)).catch(() => []))?.find(
            (t) => t.key === entry.key,
          ) ?? null)
        : null;
      if (nav !== navigationSeq) return;
      let messages = stored !== null && stored.messages.length > 0 ? stored.messages : null;
      if (messages === null && entry.remoteId !== null)
        messages = await readRemoteThread(auth, entry.remoteId, input.options);
      if (nav !== navigationSeq) return;
      if (messages === null) {
        if (selectedKey !== null) {
          const current = sessions.get(selectedKey);
          if (current) {
            current.error = "unavailable";
            emit();
            return;
          }
        }
        draftError = "unavailable";
        emit();
        return;
      }
      const session = makeSession(entry.key, {
        remoteId: entry.remoteId,
        messages,
        synced: stored?.synced ?? messages.length,
        sync: entry.remoteId ? "synced" : "local",
        ghost: false,
      });
      sessions.set(entry.key, session);
      selectedKey = entry.key;
      draftGhost = false;
      draftError = null;
      emit();
    },
    async renameThread(key, title) {
      const text = title.trim();
      if (text !== "") await patch(key, { title: text, renamed: true });
    },
    async pinThread(key, pinned) {
      await patch(key, { pinned });
    },
    async deleteThread(key) {
      const entry = threads.find((thread) => thread.key === key);
      const session = sessions.get(key);
      if (entry === undefined && session === undefined) return;
      const remoteId = entry?.remoteId ?? session?.remoteId ?? null;
      if (remoteId !== null) deleted.add(remoteId);
      if (session) {
        session.deleted = true;
        session.steeredAbort = false;
        clearSessionQueue(session);
        const current = session.activeAbort;
        session.activeAbort = null;
        if (current && !current.signal.aborted) current.abort();
        sessions.delete(key);
      }
      threads = threads.filter((thread) => thread.key !== key);
      if (selectedKey === key) {
        ++navigationSeq;
        selectedKey = null;
        draftGhost = false;
        draftError = null;
      }
      emit();
      const auth = await input.getAuth().catch(() => ({ accessToken: null }) as CloudChatAuth);
      if (remoteId !== null) void deleteRemoteThread(auth, remoteId, input.options);
      if (entry !== undefined) await save(auth, key, entry, { deleted: true });
    },
    setGhost(on) {
      const session = selectedKey !== null ? (sessions.get(selectedKey) ?? null) : null;
      if (session !== null) {
        if (session.ghost === on) return;
        session.ghost = on;
        if (on) {
          threads = threads.filter((entry) => entry.key !== session.key);
        }
        emit();
        return;
      }
      if (draftGhost === on) return;
      draftGhost = on;
      emit();
    },
    reset() {
      ++navigationSeq;
      selectedKey = null;
      draftGhost = false;
      draftError = null;
      emit();
    },
  };
}
