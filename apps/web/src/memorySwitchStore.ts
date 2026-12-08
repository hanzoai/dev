import { scopedThreadKey } from "@hanzo/dev-client-runtime/environment";
import type { ScopedThreadRef } from "@hanzo/dev-contracts";
import { create } from "zustand";
import { createJSONStorage, persist } from "zustand/middleware";

import type { DraftId } from "./composerDraftStore";
import { createMemoryStorage } from "./lib/storage";

const MEMORY_SWITCH_STORAGE_KEY = "hanzodev:thread-memory:v2";

export type MemorySwitchTarget = ScopedThreadRef | DraftId | string;

function memorySwitchKey(target: MemorySwitchTarget): string {
  return typeof target === "string" ? target : scopedThreadKey(target);
}

interface MemorySwitchState {
  /** Thread keys where memory has been explicitly disabled (Private chat enabled). */
  readonly disabledByKey: Readonly<Record<string, boolean>>;
  /** Memory is enabled by default unless the user opts the thread into Private chat. */
  readonly isMemoryEnabled: (target: MemorySwitchTarget) => boolean;
  readonly setMemoryEnabled: (target: MemorySwitchTarget, enabled: boolean) => void;
  readonly toggleMemoryEnabled: (target: MemorySwitchTarget) => boolean;
  readonly transferMemorySetting: (from: MemorySwitchTarget, to: MemorySwitchTarget) => void;
}

const memorySwitchStorage = createJSONStorage<Pick<MemorySwitchState, "disabledByKey">>(() =>
  typeof localStorage !== "undefined" ? localStorage : createMemoryStorage(),
);

export const useMemorySwitchStore = create<MemorySwitchState>()(
  persist(
    (set, get) => ({
      disabledByKey: {},
      isMemoryEnabled: (target) => get().disabledByKey[memorySwitchKey(target)] !== true,
      setMemoryEnabled: (target, enabled) => {
        const key = memorySwitchKey(target);
        set((state) => {
          const currentlyEnabled = state.disabledByKey[key] !== true;
          if (currentlyEnabled === enabled) return state;
          const next = { ...state.disabledByKey };
          if (enabled) {
            delete next[key];
          } else {
            next[key] = true;
          }
          return { disabledByKey: next };
        });
      },
      toggleMemoryEnabled: (target) => {
        const next = !get().isMemoryEnabled(target);
        get().setMemoryEnabled(target, next);
        return next;
      },
      transferMemorySetting: (from, to) => {
        const fromKey = memorySwitchKey(from);
        const toKey = memorySwitchKey(to);
        if (fromKey === toKey) return;
        const disabled = get().disabledByKey[fromKey] === true;
        if (!disabled) return;
        set((state) => {
          const next = { ...state.disabledByKey };
          delete next[fromKey];
          next[toKey] = true;
          return { disabledByKey: next };
        });
      },
    }),
    {
      name: MEMORY_SWITCH_STORAGE_KEY,
      storage: memorySwitchStorage,
      partialize: (state) => ({ disabledByKey: state.disabledByKey }),
    },
  ),
);
