import {
  createCloudChatController,
  createLocalChatHost,
  isLocalChatSlug,
  listPersonas,
  readPersona,
  type CloudChatController,
  type CloudChatState,
  type LocalChatHost,
  type Persona,
  type PersonaRecord,
  type ThreadSummary,
} from "@hanzo/dev-client-runtime/cloud-chat";
import { useCallback, useEffect, useMemo, useRef, useState, useSyncExternalStore } from "react";

import { DraftId } from "../composerDraftStore";
import { threadFor } from "./chatOrder";
import type { DevCloud, DevEnvironment } from "./runtime";

const HOME_DRAFT_BASE = "dev-home";

/**
 * Resolves the stable canonical thread key for the currently selected conversation so composer
 * drafts stay bound to that thread across remote id assignment (`null` -> remote `threadId`) and
 * never collide with another thread's draft.
 */
function resolveConversationDraftKey(
  threads: ReadonlyArray<ThreadSummary>,
  stateThreadKey: string | null,
  conversation: string | null | undefined,
): string | null {
  if (conversation) {
    return threadFor(threads, conversation)?.key ?? stateThreadKey ?? conversation;
  }
  if (conversation === null) {
    return stateThreadKey;
  }
  return stateThreadKey;
}

/** Per-conversation DraftId so switching threads preserves and restores each thread's own draft. */
export function draftTargetForConversation(threadKey: string | null): DraftId {
  return DraftId.make(threadKey ? `${HOME_DRAFT_BASE}:${threadKey}` : HOME_DRAFT_BASE);
}

/**
 * One cloud-chat controller per account (the one implementation, packages/client-runtime/cloudChat,
 * the phone uses too), so the cloud conversations in Recents are the same on web, desktop and phone.
 * The linked Mac is the controller's `local` host: its models come from `GET /v1/local-ai/models` and
 * a turn on one goes to `POST /v1/local-ai/chat` at that Mac, never to api.hanzo.ai.
 */
const controllers = new Map<
  string,
  { controller: CloudChatController; local: LocalChatHost | null; cloud: DevCloud }
>();

function controllerFor(cloud: DevCloud) {
  let held = controllers.get(cloud.api);
  if (held === undefined) {
    const box: { controller: CloudChatController; local: LocalChatHost | null; cloud: DevCloud } = {
      controller: undefined as never,
      local: null,
      cloud,
    };
    box.controller = createCloudChatController({
      getAuth: async () => ({ accessToken: await box.cloud.token(), orgId: box.cloud.org ?? null }),
      options: { baseUrl: cloud.api },
      local: () => box.local,
    });
    held = box;
    controllers.set(cloud.api, held);
  }
  // The host may hand a new token source (a refreshed session); the one controller reads the latest.
  held.cloud = cloud;
  return held;
}

export function useHomeChat(
  cloud: DevCloud,
  machine: DevEnvironment | null,
  conversation?: string | null,
) {
  const { controller } = controllerFor(cloud);
  const cloudApi = cloud.api;
  const cloudOrg = cloud.org ?? null;
  const state: CloudChatState = useSyncExternalStore(
    controller.subscribe,
    controller.getState,
    controller.getState,
  );
  const runtime = machine?.runtime ?? null;
  // oxlint-disable-next-line hanzo/no-unreasoned-state-sync -- points the shared controller's local host at the selected Mac's runtime and lists that Mac's models
  useEffect(() => {
    const held = controllers.get(cloudApi);
    if (held !== undefined) {
      held.local = runtime
        ? createLocalChatHost({
            baseUrl: runtime.zap,
            bearer: null,
            fetch: async (input, init) => {
              const token = await runtime.token();
              return fetch(input, {
                ...init,
                headers: {
                  ...(init?.headers as Record<string, string>),
                  Authorization: `Bearer ${token}`,
                },
              });
            },
          })
        : typeof window !== "undefined" &&
            (window as unknown as { __HANZO_LOCAL_FETCH_INSTALLED__?: boolean })
              .__HANZO_LOCAL_FETCH_INSTALLED__
          ? createLocalChatHost({
              baseUrl: window.location.origin,
              bearer: null,
              fetch: (input, init) => fetch(input, init),
            })
          : null;
    }
    void controller.loadLocalModels();
  }, [cloudApi, controller, runtime]);
  // oxlint-disable-next-line hanzo/no-unreasoned-state-sync -- loads the account's models and conversations into the shared cloud-chat controller's store
  useEffect(() => {
    void controller.loadModels();
    void controller.loadThreads();
  }, [controller]);
  // Personas: the org's agents, chosen per conversation. Their records are read when first used.
  const [personas, setPersonas] = useState<ReadonlyArray<Persona>>([]);
  const [persona, setPersona] = useState<string | null>(null);
  const records = useRef(new Map<string, PersonaRecord | null>());
  // oxlint-disable-next-line hanzo/no-unreasoned-state-sync -- fetches the org's personas for the cloud the host passes, dropping a reply that lands after a change or unmount
  useEffect(() => {
    let live = true;
    void (async () => {
      const held = controllers.get(cloudApi);
      if (held === undefined) return;
      const auth = { accessToken: await held.cloud.token(), orgId: cloudOrg };
      const roster = await listPersonas(auth, { baseUrl: cloudApi });
      if (live) setPersonas(roster);
    })().catch(() => {});
    return () => {
      live = false;
    };
  }, [cloudApi, cloudOrg]);
  // oxlint-disable-next-line hanzo/no-manual-memo -- the React Compiler skips useHomeChat (its effect writes the shared controller entry), so identity is kept by hand.
  const personaRecord = useCallback(async (): Promise<PersonaRecord | null> => {
    if (persona === null) return null;
    if (!records.current.has(persona)) {
      const auth = { accessToken: await cloud.token(), orgId: cloud.org ?? null };
      records.current.set(persona, await readPersona(auth, persona, { baseUrl: cloud.api }));
    }
    return records.current.get(persona) ?? null;
  }, [cloud, persona]);

  const selectedThreadKey = resolveConversationDraftKey(
    state.threads,
    state.threadKey,
    conversation,
  );
  const draftTarget = draftTargetForConversation(selectedThreadKey);
  const hasBackgroundActivity = state.activeThreadKeys.some((key) => key !== selectedThreadKey);

  // oxlint-disable-next-line hanzo/no-manual-memo -- the React Compiler skips useHomeChat (its effect writes the shared controller entry), so identity is kept by hand.
  return useMemo(
    () => ({
      state,
      controller,
      localSelected: isLocalChatSlug(state.model),
      selectedThreadKey,
      draftTarget,
      activeThreadKeys: state.activeThreadKeys,
      isSelectedSending: state.sending,
      hasBackgroundActivity,
      personas,
      persona,
      selectPersona: setPersona,
      personaRecord,
    }),
    [
      state,
      controller,
      selectedThreadKey,
      draftTarget,
      hasBackgroundActivity,
      personas,
      persona,
      personaRecord,
    ],
  );
}

/** The account's cloud conversations, newest first (pinned first): the ones hanzo.app Chat lists and the phone shows. */
export function useCloudThreads(cloud: DevCloud) {
  const { controller } = controllerFor(cloud);
  const state = useSyncExternalStore(
    controller.subscribe,
    controller.getState,
    controller.getState,
  );
  // oxlint-disable-next-line hanzo/no-unreasoned-state-sync -- loads the account's conversations into the shared cloud-chat controller's store
  useEffect(() => {
    void controller.loadThreads();
  }, [controller]);
  return {
    controller,
    threads: state.threads,
    open: state.threadKey ?? state.threadId,
    activeThreadKeys: state.activeThreadKeys,
  };
}
