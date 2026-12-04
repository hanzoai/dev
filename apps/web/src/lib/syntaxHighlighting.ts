import "@hanzodev/client-runtime/assembly-highlighting";
import {
  getSharedHighlighter,
  setCustomExtension,
  type DiffsHighlighter,
  type HighlighterTypes,
  type SupportedLanguages,
} from "@pierre/diffs";

import { DIFF_THEME_NAMES } from "./diffRendering";

// Highlights has no lexer for these dialects, so they use their base language's.
setCustomExtension("luau", "lua");
setCustomExtension("xsl", "xml");
setCustomExtension("xslt", "xml");

/**
 * Probe whether WebAssembly compilation is permitted in the current runtime.
 * Strict CSPs (without 'wasm-unsafe-eval') and Microsoft Edge Enhanced Security
 * Mode disable WebAssembly, which causes @pierre/highlights to throw at import.
 */
function supportsWasm(): boolean {
  try {
    if (typeof WebAssembly !== "object" || typeof WebAssembly.Module !== "function") {
      return false;
    }
    // Minimal valid 8-byte WebAssembly module header.
    new WebAssembly.Module(new Uint8Array([0x00, 0x61, 0x73, 0x6d, 0x01, 0x00, 0x00, 0x00]));
    return true;
  } catch {
    return false;
  }
}

/**
 * Highlights' hand-written WASM lexers tokenize large files 10-40x faster than
 * Shiki and never backtrack like Shiki's JS regex engine. Fall back to the pure-JS
 * Shiki engine when WebAssembly is blocked (e.g. Edge Enhanced Security Mode or CSP).
 * Only one highlighter type can be active per thread, so every creation site must
 * pass this value.
 */
export const PREFERRED_HIGHLIGHTER: HighlighterTypes = supportsWasm() ? "highlights" : "shiki-js";

const highlighterPromiseCache = new Map<string, Promise<DiffsHighlighter>>();

async function loadHighlighter(
  language: string,
  preferredHighlighter: HighlighterTypes,
): Promise<DiffsHighlighter> {
  try {
    return await getSharedHighlighter({
      // Both palettes, so switching appearance never needs a new highlighter.
      themes: Object.values(DIFF_THEME_NAMES),
      langs: [language as SupportedLanguages],
      preferredHighlighter,
    });
  } catch (error) {
    if (preferredHighlighter !== "shiki-js") {
      return await getSharedHighlighter({
        themes: Object.values(DIFF_THEME_NAMES),
        langs: [language as SupportedLanguages],
        preferredHighlighter: "shiki-js",
      });
    }
    throw error;
  }
}

export function getSyntaxHighlighterPromise(language: string): Promise<DiffsHighlighter> {
  const cached = highlighterPromiseCache.get(language);
  if (cached) return cached;

  // Never evict a rejected promise for "text" synchronously in .catch():
  // React 19 `use()` re-reads the cache on wake-up, so evicting on failure creates
  // a brand-new pending promise on every render and locks the code block in an
  // infinite Suspense loop.
  const promise = loadHighlighter(language, PREFERRED_HIGHLIGHTER).catch((error) => {
    if (language === "text") {
      throw error;
    }
    return getSyntaxHighlighterPromise("text");
  });
  highlighterPromiseCache.set(language, promise);
  return promise;
}
