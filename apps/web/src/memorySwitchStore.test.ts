import { EnvironmentId, ThreadId } from "@hanzo/dev-contracts";
import { beforeEach, describe, expect, it } from "vite-plus/test";

import type { DraftId } from "./composerDraftStore";
import { useMemorySwitchStore } from "./memorySwitchStore";

describe("useMemorySwitchStore", () => {
  beforeEach(() => {
    useMemorySwitchStore.setState({ disabledByKey: {} });
  });

  it("defaults on (memory enabled) and persists Private chat opt-out toggles per thread", () => {
    const threadA = {
      environmentId: EnvironmentId.make("env-1"),
      threadId: ThreadId.make("thread-a"),
    };
    const threadB = {
      environmentId: EnvironmentId.make("env-1"),
      threadId: ThreadId.make("thread-b"),
    };

    expect(useMemorySwitchStore.getState().isMemoryEnabled(threadA)).toBe(true);
    expect(useMemorySwitchStore.getState().toggleMemoryEnabled(threadA)).toBe(false);
    expect(useMemorySwitchStore.getState().isMemoryEnabled(threadA)).toBe(false);
    expect(useMemorySwitchStore.getState().isMemoryEnabled(threadB)).toBe(true);

    expect(useMemorySwitchStore.getState().toggleMemoryEnabled(threadA)).toBe(true);
    expect(useMemorySwitchStore.getState().isMemoryEnabled(threadA)).toBe(true);
  });

  it("transfers a private/memory-disabled draft setting to the created thread", () => {
    const draftId = "draft-1" as DraftId;
    const threadRef = {
      environmentId: EnvironmentId.make("env-1"),
      threadId: ThreadId.make("thread-created"),
    };

    useMemorySwitchStore.getState().setMemoryEnabled(draftId, false);
    useMemorySwitchStore.getState().transferMemorySetting(draftId, threadRef);

    expect(useMemorySwitchStore.getState().isMemoryEnabled(draftId)).toBe(true);
    expect(useMemorySwitchStore.getState().isMemoryEnabled(threadRef)).toBe(false);
  });
});
