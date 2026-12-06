import { describe, expect, it, vi } from "vite-plus/test";
import { DEFAULT_RESOLVED_KEYBINDINGS } from "@hanzo/dev-shared/keybindings";
import { DraftId } from "../../composerDraftStore";
import { composerCommandKeyHandler } from "./composerCommandKey";
import type { ComposerCommandItem } from "./ComposerCommandMenu";

function makeHandler(overrides: { menuOpen?: boolean } = {}) {
  const submitComposer = vi.fn();
  const onSelectComposerItem = vi.fn();
  const nudgeComposerMenuHighlight = vi.fn();
  const dismissComposerTrigger = vi.fn();
  const menuItem: ComposerCommandItem = {
    id: "slash:clear",
    type: "slash-command",
    command: "clear",
    label: "/clear",
    description: "Clear session",
  };
  const handler = composerCommandKeyHandler({
    keybindings: DEFAULT_RESOLVED_KEYBINDINGS,
    getShortcutContext: () => ({
      terminalFocus: false,
      terminalOpen: false,
      previewFocus: false,
      previewOpen: false,
      isWeb: true,
      isDesktop: false,
    }),
    sendShortcut: "enter",
    routeKind: "draft",
    phase: "ready",
    canSteer: true,
    followUpBehavior: "steer",
    isSoftwareKeyboardOpen: false,
    isLiteralPendingAnswer: false,
    pendingUserInputs: [],
    promptHistoryEntries: [],
    promptHistoryPositionRef: { current: null },
    composerDraftTarget: DraftId.make("draft-1"),
    promptRef: { current: "/cl" },
    composerImagesRef: { current: [] },
    composerFilesRef: { current: [] },
    composerTerminalContextsRef: { current: [] },
    composerPreviewAnnotations: [],
    composerReviewComments: [],
    composerEditorRef: { current: null },
    composerMenuOpenRef: { current: overrides.menuOpen ?? true },
    composerMenuItemsRef: { current: [menuItem] },
    activeComposerMenuItemRef: { current: menuItem },
    setComposerDraftPrompt: vi.fn(),
    setComposerDraftThreadContexts: vi.fn(),
    setComposerDraftEnvironmentContexts: vi.fn(),
    setComposerCursor: vi.fn(),
    setComposerTrigger: vi.fn(),
    setComposerHighlightedItemId: vi.fn(),
    dismissComposerTrigger,
    nudgeComposerMenuHighlight,
    onSelectComposerItem,
    resolveActiveComposerTrigger: () => ({ trigger: null }),
    readComposerSnapshot: () => ({ value: "/cl" }),
    applyPromptReplacement: vi.fn(() => false),
    submitComposer,
    promptSuggestion: null,
    dismissPromptSuggestion: vi.fn(),
  });
  return {
    handler,
    submitComposer,
    onSelectComposerItem,
    nudgeComposerMenuHighlight,
    dismissComposerTrigger,
  };
}

describe("composerCommandKeyHandler IME safety", () => {
  it.each([
    { label: "isComposing Enter", key: "Enter", init: { isComposing: true } },
    { label: "keyCode 229 Enter", key: "Enter", init: { keyCode: 229 } },
    { label: "Process key", key: "Process", init: { keyCode: 229 } },
    { label: "isComposing ArrowDown", key: "ArrowDown", init: { isComposing: true } },
    { label: "isComposing Tab", key: "Tab", init: { isComposing: true } },
  ])(
    "ignores $label during CJK composition even when the command menu is open",
    ({ key, init }) => {
      const { handler, submitComposer, onSelectComposerItem, nudgeComposerMenuHighlight } =
        makeHandler({ menuOpen: true });
      const event = {
        key,
        shiftKey: false,
        altKey: false,
        metaKey: false,
        ctrlKey: false,
        isComposing: false,
        keyCode: 0,
        repeat: false,
        target: null,
        ...init,
      } as unknown as KeyboardEvent;

      expect(handler(key, event)).toBe(false);
      expect(submitComposer).not.toHaveBeenCalled();
      expect(onSelectComposerItem).not.toHaveBeenCalled();
      expect(nudgeComposerMenuHighlight).not.toHaveBeenCalled();
    },
  );

  it("submits on plain Enter once IME composition ends and menu is closed", () => {
    const { handler, submitComposer } = makeHandler({ menuOpen: false });
    const event = {
      key: "Enter",
      shiftKey: false,
      altKey: false,
      metaKey: false,
      ctrlKey: false,
      isComposing: false,
      keyCode: 13,
      repeat: false,
      target: null,
    } as unknown as KeyboardEvent;

    expect(handler("Enter", event)).toBe(true);
    expect(submitComposer).toHaveBeenCalledTimes(1);
  });
});
