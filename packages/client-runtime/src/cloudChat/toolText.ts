/**
 * Tool calls a model writes as text (`{"tool":"fs","args":{…}}`, `<tool_call>`, DSML) in a chat
 * that offers no tools. Nothing can run them, so they are never shown: held back while they
 * stream, taken out when the reply ends, and a reply that was only a call says so plainly.
 */

import { mFallback, msg } from "gt-i18n";

/** One tool call a model wrote as text: the tool it named and what it passed. */
export interface TextToolCall {
  readonly name: string;
  readonly args: unknown;
}

/** What a reply says once the tool calls written into it are taken out. */
export interface ToolTextSplit {
  readonly text: string;
  readonly calls: ReadonlyArray<TextToolCall>;
}

/**
 * Said to every model the cloud chat asks: it has no tools here. It keeps most models from
 * writing a call at all; `splitToolText` handles the ones that still do.
 */
export const NO_TOOLS_NOTE =
  "This conversation gives you no tools: no file system, shell, browser, workspace or web access, " +
  "and nothing you write is run. Never write a tool call, function call or JSON command as your " +
  "answer. Answer directly from the conversation and the files attached to it; when something " +
  "would need a tool, say what the person can do instead.\n\n" +
  "Rich UI & Formatting: This chat renders rich Markdown (headings, tables, callouts, images, " +
  "clickable links [label](https://...) — never wrap URLs in backticks), live inline ```svg " +
  "graphics, live sandboxed interactive ```html cards/widgets (styled cleanly with CSS variables " +
  "var(--card), var(--fg), var(--muted), var(--border), var(--accent), var(--radius)), and " +
  "```mermaid diagrams. When presenting a person, organization, comparison, visual explanation, " +
  "or interactive tool where a visual card or graphic genuinely elevates the answer, render a " +
  "clean ```html card (e.g., profile card with photo or crisp initials avatar, role, concise bio, " +
  "and clickable links) or ```svg diagram. Keep quick, simple questions concise and direct.";

const NAME_KEYS = ["tool", "tool_name", "name", "function", "recipient_name"] as const;
const ARG_KEYS = ["args", "arguments", "parameters", "params", "input", "tool_input"] as const;
const EXTRA_KEYS = new Set(["id", "type", "call_id", "index"]);
/** First keys a streaming object may open with that make it look like a tool call. */
const OPENING_KEYS = [...NAME_KEYS, "type", "tool_calls", "tool_uses"];

const isRecord = (value: unknown): value is Record<string, unknown> =>
  typeof value === "object" && value !== null && !Array.isArray(value);

/** The tool call one JSON value is, when it is shaped like one; null otherwise. */
function callOf(value: unknown): TextToolCall | null {
  if (!isRecord(value)) return null;
  // OpenAI's own shape: {"type":"function","function":{"name":…,"arguments":…}}.
  if (isRecord(value.function) && typeof value.function.name === "string") {
    if (Object.keys(value).some((key) => key !== "function" && !EXTRA_KEYS.has(key))) return null;
    return callOf(value.function);
  }
  const nameKey = NAME_KEYS.find((key) => typeof value[key] === "string" && value[key] !== "");
  const argKey = ARG_KEYS.find((key) => key in value);
  if (nameKey === undefined || argKey === undefined) return null;
  const args = value[argKey];
  if (!(isRecord(args) || typeof args === "string" || args === null)) return null;
  // Anything else in the object makes it data the person may have asked for, not a call.
  for (const key of Object.keys(value)) {
    if (key !== nameKey && key !== argKey && !EXTRA_KEYS.has(key)) return null;
  }
  return { name: String(value[nameKey]), args };
}

/** The tool calls a JSON value holds (one, a list, or `{"tool_calls":[…]}`); null when it is not only calls. */
function callsOf(value: unknown): TextToolCall[] | null {
  if (isRecord(value)) {
    const list = value.tool_calls ?? value.tool_uses;
    if (Array.isArray(list) && Object.keys(value).length === 1) return callsOf(list);
    const one = callOf(value);
    return one === null ? null : [one];
  }
  if (Array.isArray(value) && value.length > 0) {
    const all = value.map(callOf);
    return all.every((one): one is TextToolCall => one !== null) ? all : null;
  }
  return null;
}

/** Where the JSON value that opens at `start` ends (exclusive), or -1 when it does not close. */
function jsonEnd(text: string, start: number): number {
  let depth = 0;
  let inString = false;
  for (let i = start; i < text.length; i++) {
    const ch = text[i];
    if (inString) {
      if (ch === "\\") i++;
      else if (ch === '"') inString = false;
      continue;
    }
    if (ch === '"') inString = true;
    else if (ch === "{" || ch === "[") depth++;
    else if (ch === "}" || ch === "]") {
      depth--;
      if (depth === 0) return i + 1;
      if (depth < 0) return -1;
    }
  }
  return -1;
}

const parse = (text: string): unknown => {
  try {
    return JSON.parse(text);
  } catch {
    return undefined;
  }
};

/** Blocks some models write their calls in, whatever is inside them. */
const TAGGED = [
  /<tool_calls?>[\s\S]*?(?:<\/tool_calls?>|$)/g,
  /<function_calls>[\s\S]*?(?:<\/function_calls>|$)/g,
  /<[|｜]DSML[|｜]tool_calls>[\s\S]*?(?:<\/[|｜]DSML[|｜]tool_calls>|$)/g,
  /<[|｜]tool▁calls▁begin[|｜]>[\s\S]*?(?:<[|｜]tool▁calls▁end[|｜]>|$)/g,
];

/** The name a tagged block gives its tool, as best it can be read. */
function taggedName(block: string): string {
  const json = block.indexOf("{");
  if (json >= 0) {
    const end = jsonEnd(block, json);
    const calls = end > 0 ? callsOf(parse(block.slice(json, end))) : null;
    if (calls?.[0]) return calls[0].name;
  }
  const named =
    /(?:name|invoke)\s*=\s*["']?([\w.-]+)/.exec(block) ?? /<function=([\w.-]+)/.exec(block);
  return named?.[1] ?? "tool";
}

/** A fence closing the text: its body when the text ends in ``` or ```json around one value. */
const CLOSING_FENCE =
  /(^|\n)[ \t]*```[ \t]*(?:json|tool_call|tool)?[ \t]*\n((?:(?!```)[\s\S])*)\n[ \t]*```$/;

/** The tool calls the text ends with, and where they begin; null when it does not end with one. */
function trailingCalls(
  text: string,
): { readonly at: number; readonly calls: TextToolCall[] } | null {
  const fenced = CLOSING_FENCE.exec(text);
  if (fenced) {
    const calls = callsOf(parse(fenced[2]!.trim()));
    return calls === null ? null : { at: fenced.index + fenced[1]!.length, calls };
  }
  if (!text.endsWith("}") && !text.endsWith("]")) return null;
  const opener = /(^|\n)[ \t]*([{[])/g;
  for (let m = opener.exec(text); m !== null; m = opener.exec(text)) {
    const start = m.index + m[0].length - 1;
    if (jsonEnd(text, start) !== text.length) continue;
    const calls = callsOf(parse(text.slice(start)));
    return calls === null ? null : { at: m.index + m[1]!.length, calls };
  }
  return null;
}

/**
 * Takes tool calls written as text out of a reply: tagged blocks anywhere, and JSON shaped only
 * like a call (bare or fenced, on its own lines) where the reply ends with it. A call quoted as
 * an example with words after it stays, and so does JSON with any key a call lacks: that is data.
 */
export function splitToolText(reply: string): ToolTextSplit {
  const calls: TextToolCall[] = [];
  let text = reply;
  for (const tag of TAGGED) {
    text = text.replace(tag, (block) => {
      calls.push({ name: taggedName(block), args: null });
      return "";
    });
  }
  text = text.trimEnd();
  for (let found = trailingCalls(text); found !== null; found = trailingCalls(text)) {
    calls.unshift(...found.calls);
    text = text.slice(0, found.at).trimEnd();
  }
  if (calls.length === 0) return { text: reply, calls };
  return { text: text.replace(/\n{3,}/g, "\n\n").trim(), calls };
}

/** Whether the start of an unfinished JSON value could still be a tool call. */
function mayBeCall(open: string): boolean {
  const body = open.replace(/^\[\s*/, "");
  if (open.startsWith("[") && body === "") return true;
  if (!body.startsWith("{")) return false;
  const key = /^\{\s*("([^"]*)("?))?/.exec(body);
  if (key === null || key[1] === undefined) return true;
  const name = key[2] ?? "";
  return key[3] === '"'
    ? OPENING_KEYS.includes(name)
    : OPENING_KEYS.some((k) => k.startsWith(name));
}

/**
 * What of a reply still streaming may be shown: the reply with finished calls taken out, cut
 * where an unfinished one may be starting (a JSON value on its own line whose first key a call
 * would have, an open tagged block, or an opening code fence) so a call is never drawn while it
 * is written. When it turns out not to be one, it shows as soon as it closes.
 */
export function shownWhileStreaming(reply: string): string {
  const { text } = splitToolText(reply);
  let cut = text.length;
  const tagged =
    /<(?:tool_calls?|function_calls|[|｜]DSML[|｜]tool_calls|[|｜]tool▁calls▁begin[|｜])/.exec(
      text,
    );
  if (tagged) cut = Math.min(cut, tagged.index);
  // A partial tag at the very end ("<tool", "<｜DS") is held until it says what it is.
  const partialTag = /<[\w|｜▁]{0,20}$/.exec(text);
  if (partialTag) cut = Math.min(cut, partialTag.index);
  const opener = /(^|\n)[ \t]*([{[])/g;
  for (let m = opener.exec(text); m !== null; m = opener.exec(text)) {
    const start = m.index + m[0].length - 1;
    if (jsonEnd(text, start) >= 0) continue;
    if (mayBeCall(text.slice(start, start + 80))) {
      cut = Math.min(cut, m.index);
      break;
    }
  }
  const fence =
    /(^|\n)[ \t]*```[ \t]*(?:json|tool_call|tool)?[ \t]*(\n[ \t]*([{[][\s\S]*)?)?$/.exec(text);
  if (fence && !text.slice(fence.index + fence[1]!.length + 3).includes("```")) {
    const inside = fence[3] ?? "";
    if (inside === "" || mayBeCall(inside.slice(0, 80))) cut = Math.min(cut, fence.index);
  }
  return text.slice(0, cut).trimEnd();
}

/** The names of the tools a reply asked for, each once, for a sentence. */
const toolNames = (calls: ReadonlyArray<TextToolCall>): string =>
  [...new Set(calls.map((call) => call.name))].join(", ");

/**
 * A finished reply as the chat keeps and shows it: tool calls written as text taken out, and a
 * reply that was nothing else saying which tool was asked for and that nothing was run.
 */
export function settleReply(reply: string): string {
  const { text, calls } = splitToolText(reply);
  if (calls.length === 0) return reply;
  if (text !== "") return text;
  return mFallback(
    msg(
      "The model asked to use a tool ({tools}) that this chat cannot run, so nothing was done. Ask again, or attach the files you want it to read.",
      { tools: toolNames(calls) },
    ),
  );
}

/** A thread's turns with each answer settled (`settleReply`): threads kept before it are drawn clean. */
export function settleMessages<T extends { readonly role: string; readonly content: string }>(
  messages: ReadonlyArray<T>,
): T[] {
  return messages.map((message) =>
    message.role === "assistant" ? { ...message, content: settleReply(message.content) } : message,
  );
}
