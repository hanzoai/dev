import { useGT } from "gt-react";
import { CodeIcon, EyeIcon, Maximize2Icon } from "lucide-react";
import { use, useEffect, useId, useMemo, useRef, useState, type ReactNode } from "react";

import { RenderErrorBoundary } from "../RenderErrorBoundary";
import { Button } from "../ui/button";
import { Tooltip, TooltipPopup, TooltipTrigger } from "../ui/tooltip";
import { MarkdownCodeBlock } from "./MarkdownCodeBlock";
import { findRevealRef, MarkdownFindContext } from "./markdownFindContext";

const BLOCKED_SVG_TAGS = new Set([
  "script",
  "iframe",
  "object",
  "embed",
  "foreignobject",
  "applet",
  "base",
  "meta",
  "link",
]);

/**
 * Sanitizes an inline SVG string using the browser's XML parser so it can be rendered
 * safely inside chat messages without script execution or event handler injection.
 */
function sanitizeInlineSvg(raw: string): string | null {
  const trimmed = raw.trim();
  if (!trimmed || !/<svg[\s>]/i.test(trimmed) || typeof DOMParser === "undefined") {
    return null;
  }
  try {
    const parser = new DOMParser();
    const doc = parser.parseFromString(trimmed, "image/svg+xml");
    const svg = doc.documentElement;
    if (!svg || svg.tagName.toLowerCase() !== "svg" || doc.querySelector("parsererror")) {
      return null;
    }
    const walk = (node: Element) => {
      for (const child of Array.from(node.children)) {
        if (BLOCKED_SVG_TAGS.has(child.tagName.toLowerCase())) {
          child.remove();
          continue;
        }
        walk(child);
      }
      for (const attr of Array.from(node.attributes)) {
        const name = attr.name.toLowerCase();
        const val = attr.value.trim().toLowerCase();
        if (name.startsWith("on") || name === "srcdoc") {
          node.removeAttribute(attr.name);
          continue;
        }
        if (
          (name === "href" || name === "xlink:href" || name === "src") &&
          (val.startsWith("javascript:") || val.startsWith("data:text/html"))
        ) {
          node.removeAttribute(attr.name);
        }
      }
    };
    walk(svg);
    if (!svg.getAttribute("xmlns")) {
      svg.setAttribute("xmlns", "http://www.w3.org/2000/svg");
    }
    svg.setAttribute("style", "max-width:100%;height:auto;display:block;");
    return new XMLSerializer().serializeToString(svg);
  } catch {
    return null;
  }
}

/**
 * Heuristic deciding whether a fenced ```html block represents a rich visual card, graphic,
 * or interactive widget (default to live preview) versus a tiny inline code snippet (default to code).
 */
export function shouldAutoPreviewHtml(code: string): boolean {
  const trimmed = code.trim();
  if (trimmed.length < 40) return false;
  return /<(?:!doctype|html|div|section|article|header|main|aside|nav|figure|table|svg|canvas|style|form|card|button|img)\b/i.test(
    trimmed,
  );
}

function buildSandboxedHtmlDoc(code: string, theme: "light" | "dark", frameId: string): string {
  const isDark = theme === "dark";
  const baseStyle = `
<style data-hanzo-sandbox-base>
  :root {
    color-scheme: ${isDark ? "dark" : "light"};
    --bg: ${isDark ? "#0d0d10" : "#ffffff"};
    --card: ${isDark ? "#141418" : "#f8f8fa"};
    --fg: ${isDark ? "#f4f4f5" : "#09090b"};
    --muted: ${isDark ? "#a1a1aa" : "#52525b"};
    --border: ${isDark ? "rgba(255,255,255,0.10)" : "rgba(0,0,0,0.10)"};
    --accent: ${isDark ? "#ffffff" : "#18181b"};
    --accent-fg: ${isDark ? "#09090b" : "#ffffff"};
    --radius: 14px;
  }
  *, *::before, *::after { box-sizing: border-box; }
  html, body {
    margin: 0;
    padding: 0;
    background: transparent;
    color: var(--fg);
    font-family: -apple-system, BlinkMacSystemFont, "Inter", "Segoe UI", system-ui, sans-serif;
    font-size: 14px;
    line-height: 1.5;
    -webkit-font-smoothing: antialiased;
  }
  body {
    padding: 12px;
    overflow-x: hidden;
  }
  a {
    color: inherit;
    text-decoration-color: var(--muted);
    text-underline-offset: 3px;
  }
  a:hover { opacity: 0.85; }
  img { max-width: 100%; height: auto; }
</style>`;

  const bridgeScript = `
<script data-hanzo-sandbox-bridge>
(function () {
  var id = ${JSON.stringify(frameId)};
  function reportHeight() {
    var h = Math.max(
      document.body ? document.body.scrollHeight : 0,
      document.documentElement ? document.documentElement.scrollHeight : 0
    );
    window.parent.postMessage({ type: "hanzo:html-height", id: id, height: h }, "*");
  }
  if (typeof ResizeObserver !== "undefined" && document.body) {
    new ResizeObserver(reportHeight).observe(document.body);
  }
  window.addEventListener("load", reportHeight);
  setTimeout(reportHeight, 60);
  setTimeout(reportHeight, 240);
  document.addEventListener("click", function (ev) {
    var el = ev.target && ev.target.closest ? ev.target.closest("a[href]") : null;
    if (!el) return;
    var href = el.getAttribute("href") || "";
    if (/^https?:\\/\\//i.test(href)) {
      ev.preventDefault();
      window.parent.postMessage({ type: "hanzo:html-open-link", id: id, href: href }, "*");
    }
  }, true);
})();
</script>`;

  const trimmed = code.trim();
  if (/<html[\s>]/i.test(trimmed)) {
    const withStyle = /<\/head>/i.test(trimmed)
      ? trimmed.replace(/<\/head>/i, `${baseStyle}</head>`)
      : `${baseStyle}${trimmed}`;
    return /<\/body>/i.test(withStyle)
      ? withStyle.replace(/<\/body>/i, `${bridgeScript}</body>`)
      : `${withStyle}${bridgeScript}`;
  }
  return `<!doctype html><html><head><meta charset="utf-8" /><meta name="viewport" content="width=device-width,initial-scale=1" />${baseStyle}</head><body>${trimmed}${bridgeScript}</body></html>`;
}

export function MarkdownSvgCodeBlock({
  code,
  fenceTitle,
  theme,
  isStreaming,
  onExpand,
  children,
}: {
  code: string;
  fenceTitle: string | null;
  theme: "light" | "dark";
  isStreaming: boolean;
  onExpand: (imageUrl: string) => void;
  children: ReactNode;
}) {
  const gt = useGT();
  const [showCode, setShowCode] = useState(false);
  const searching = use(MarkdownFindContext);
  const sourceRevealRef = findRevealRef(() => setShowCode(true));
  const sanitized = useMemo(
    () => (isStreaming ? null : sanitizeInlineSvg(code)),
    [code, isStreaming],
  );
  const showGraphic = !showCode && !isStreaming && sanitized !== null;
  const toggleLabel = showCode ? gt("Show graphic") : gt("Show code");

  const handleExpand = () => {
    if (!sanitized) return;
    const dataUrl = `data:image/svg+xml;charset=utf-8,${encodeURIComponent(sanitized)}`;
    onExpand(dataUrl);
  };

  return (
    <MarkdownCodeBlock
      code={code}
      language="svg"
      fenceTitle={fenceTitle}
      theme={theme}
      isStreaming={isStreaming}
      canWrap={!showGraphic}
      diagram={showGraphic}
      viewToggle={
        isStreaming || sanitized === null ? null : (
          <div className="flex items-center gap-0.5">
            {showGraphic ? (
              <Tooltip>
                <TooltipTrigger
                  render={
                    <Button
                      type="button"
                      variant="ghost-muted"
                      size="icon-xs"
                      onClick={handleExpand}
                      aria-label={gt("Expand graphic")}
                    />
                  }
                >
                  <Maximize2Icon className="size-3" />
                </TooltipTrigger>
                <TooltipPopup side="top">{gt("Expand graphic")}</TooltipPopup>
              </Tooltip>
            ) : null}
            <Tooltip>
              <TooltipTrigger
                render={
                  <Button
                    type="button"
                    variant="ghost-muted"
                    size="icon-xs"
                    onClick={() => setShowCode((value) => !value)}
                    aria-label={toggleLabel}
                  />
                }
              >
                {showCode ? <EyeIcon className="size-3" /> : <CodeIcon className="size-3" />}
              </TooltipTrigger>
              <TooltipPopup side="top">{toggleLabel}</TooltipPopup>
            </Tooltip>
          </div>
        )
      }
    >
      {showGraphic ? (
        <RenderErrorBoundary resetKeys={[code, theme]} fallback={children}>
          <div
            data-chat-markdown-svg=""
            className="flex w-full items-center justify-center overflow-x-auto p-4 [&_svg]:max-h-[480px] [&_svg]:max-w-full"
            // Safe: sanitized via DOMParser XML allow-list (scripts, event handlers, foreignObject stripped).
            dangerouslySetInnerHTML={{ __html: sanitized }}
          />
          {searching ? (
            <pre ref={sourceRevealRef} hidden aria-hidden>
              {code}
            </pre>
          ) : null}
        </RenderErrorBoundary>
      ) : (
        children
      )}
    </MarkdownCodeBlock>
  );
}

export function MarkdownHtmlCodeBlock({
  code,
  fenceTitle,
  theme,
  isStreaming,
  children,
}: {
  code: string;
  fenceTitle: string | null;
  theme: "light" | "dark";
  isStreaming: boolean;
  children: ReactNode;
}) {
  const gt = useGT();
  const frameId = useId();
  const autoPreview = useMemo(() => shouldAutoPreviewHtml(code), [code]);
  const [viewMode, setViewMode] = useState<"auto" | "preview" | "code">("auto");
  const [height, setHeight] = useState(220);
  const iframeRef = useRef<HTMLIFrameElement | null>(null);
  const searching = use(MarkdownFindContext);
  const sourceRevealRef = findRevealRef(() => setViewMode("code"));

  const showPreview =
    !isStreaming &&
    code.trim().length > 0 &&
    (viewMode === "preview" || (viewMode === "auto" && autoPreview));

  const srcDoc = useMemo(
    () => (showPreview ? buildSandboxedHtmlDoc(code, theme, frameId) : ""),
    [code, frameId, showPreview, theme],
  );

  useEffect(() => {
    if (!showPreview) return;
    const onMessage = (ev: MessageEvent) => {
      if (iframeRef.current && ev.source !== iframeRef.current.contentWindow) return;
      const data = ev.data as {
        type?: unknown;
        id?: unknown;
        height?: unknown;
        href?: unknown;
      } | null;
      if (!data || data.id !== frameId) return;
      if (
        data.type === "hanzo:html-height" &&
        typeof data.height === "number" &&
        Number.isFinite(data.height)
      ) {
        setHeight(Math.max(64, Math.min(720, Math.ceil(data.height) + 4)));
      } else if (
        data.type === "hanzo:html-open-link" &&
        typeof data.href === "string" &&
        /^https?:\/\//i.test(data.href)
      ) {
        window.open(data.href, "_blank", "noopener,noreferrer");
      }
    };
    window.addEventListener("message", onMessage);
    return () => window.removeEventListener("message", onMessage);
  }, [frameId, showPreview]);

  const toggleLabel = showPreview ? gt("Show code") : gt("Show preview");

  return (
    <MarkdownCodeBlock
      code={code}
      language="html"
      fenceTitle={fenceTitle}
      theme={theme}
      isStreaming={isStreaming}
      canWrap={!showPreview}
      diagram={showPreview}
      viewToggle={
        isStreaming ? null : (
          <Tooltip>
            <TooltipTrigger
              render={
                <Button
                  type="button"
                  variant="ghost-muted"
                  size="icon-xs"
                  onClick={() => setViewMode(showPreview ? "code" : "preview")}
                  aria-label={toggleLabel}
                />
              }
            >
              {showPreview ? <CodeIcon className="size-3" /> : <EyeIcon className="size-3" />}
            </TooltipTrigger>
            <TooltipPopup side="top">{toggleLabel}</TooltipPopup>
          </Tooltip>
        )
      }
    >
      {showPreview ? (
        <RenderErrorBoundary resetKeys={[code, theme]} fallback={children}>
          <iframe
            ref={iframeRef}
            data-chat-markdown-html=""
            title={fenceTitle ?? gt("Interactive preview")}
            sandbox="allow-scripts"
            srcDoc={srcDoc}
            style={{ height: `${height}px` }}
            className="block w-full border-0 bg-transparent"
          />
          {searching ? (
            <pre ref={sourceRevealRef} hidden aria-hidden>
              {code}
            </pre>
          ) : null}
        </RenderErrorBoundary>
      ) : (
        children
      )}
    </MarkdownCodeBlock>
  );
}
