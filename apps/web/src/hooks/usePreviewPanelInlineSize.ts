import { useState } from "react";

import { type ResizableWidthHandlers, useResizableWidth } from "./useResizableWidth";
import { observeResize } from "../lib/observeResize";

export interface PreviewPanelInlineSize {
  readonly width: number;
  readonly minWidth?: number;
  readonly maxWidth?: number;
  readonly setWidth?: (width: number) => void;
  readonly handlers: ResizableWidthHandlers;
  /** Ref-callback body for the panel host: measures the row the panel shares. */
  readonly observeRow: (host: HTMLElement) => () => void;
}

const PREVIEW_PANEL_WIDTH_STORAGE_KEY = "hanzodev:preview-panel-width";
const PREVIEW_PANEL_MIN_WIDTH = 360;
const PREVIEW_PANEL_COMPACT_MIN_WIDTH = 240;
const PREVIEW_PANEL_MAX_WIDTH_FRACTION = 0.7;
const PREVIEW_PANEL_COMPACT_WIDTH_FRACTION = 0.45;
/** Below this, the sibling chat column's composer overflows. */
const SIBLING_COLUMN_MIN_WIDTH = 360;
const PREVIEW_PANEL_DEFAULT_WIDTH = 540;

export function resolvePreviewPanelWidthBounds(
  viewportWidth: number,
  containerWidth?: number,
): { readonly minWidth: number; readonly maxWidth: number } {
  const safeViewport = Number.isFinite(viewportWidth) && viewportWidth > 0 ? viewportWidth : 1280;
  const fractionCap = Math.floor(safeViewport * PREVIEW_PANEL_MAX_WIDTH_FRACTION);
  const safeContainer =
    containerWidth !== undefined && Number.isFinite(containerWidth) && containerWidth > 0
      ? Math.floor(containerWidth)
      : undefined;

  const minWidth =
    safeContainer === undefined
      ? Math.min(PREVIEW_PANEL_MIN_WIDTH, safeViewport)
      : Math.min(
          PREVIEW_PANEL_MIN_WIDTH,
          Math.max(
            PREVIEW_PANEL_COMPACT_MIN_WIDTH,
            Math.floor(safeContainer * PREVIEW_PANEL_COMPACT_WIDTH_FRACTION),
          ),
          safeContainer,
        );

  const containerCap =
    safeContainer === undefined
      ? Infinity
      : Math.min(safeContainer, safeContainer - SIBLING_COLUMN_MIN_WIDTH);

  // Keep max >= min; an inverted clamp would overwrite the saved width on drag end.
  const maxWidth = Math.max(minWidth, Math.min(fractionCap, containerCap));
  return { minWidth, maxWidth };
}

export function usePreviewPanelInlineSize(
  options: {
    readonly enabled?: boolean | undefined;
    readonly widthStorageKey?: string | undefined;
    readonly defaultWidth?: number | undefined;
    readonly container?: HTMLElement | null | undefined;
  } = {},
): PreviewPanelInlineSize {
  const enabled = options.enabled ?? true;
  const container = options.container;
  const [bounds, setBounds] = useState(() =>
    resolvePreviewPanelWidthBounds(typeof window === "undefined" ? 1280 : window.innerWidth),
  );
  const { width, setWidth, handlers } = useResizableWidth({
    storageKey: options.widthStorageKey ?? PREVIEW_PANEL_WIDTH_STORAGE_KEY,
    defaultWidth: options.defaultWidth ?? PREVIEW_PANEL_DEFAULT_WIDTH,
    minWidth: bounds.minWidth,
    maxWidth: bounds.maxWidth,
    edge: "left",
  });
  const observeRow = (host: HTMLElement) => {
    const row = container ?? (enabled ? host.parentElement : null) ?? null;
    // Ref callbacks run before paint, so the width is clamped without an over-wide
    // flash on mount. Only the derived bounds are stored: the row resizes every frame
    // of a sidebar drag, but unchanged bounds skip re-rendering the owner.
    const measure = () => {
      const next = resolvePreviewPanelWidthBounds(window.innerWidth, row?.clientWidth);
      setBounds((current) =>
        current.minWidth === next.minWidth && current.maxWidth === next.maxWidth ? current : next,
      );
    };
    measure();
    let frame = 0;
    const onResize = () => {
      if (frame !== 0) return;
      frame = window.requestAnimationFrame(() => {
        frame = 0;
        measure();
      });
    };
    window.addEventListener("resize", onResize);
    const stopObserving = row ? observeResize(row, measure) : undefined;
    return () => {
      window.removeEventListener("resize", onResize);
      if (frame !== 0) window.cancelAnimationFrame(frame);
      stopObserving?.();
    };
  };
  return {
    width,
    minWidth: bounds.minWidth,
    maxWidth: bounds.maxWidth,
    setWidth,
    handlers,
    observeRow,
  };
}
