// @effect-diagnostics globalDate:off -- Test fixtures build timestamps outside an Effect runtime.
import { describe, expect, it } from "vite-plus/test";

import {
  CloudChatError,
  createCloudChatController,
  createSseParser,
  listChatModels,
  needsWebSearch,
  withAuto,
  parseChatModels,
  runInCloud,
  streamChatReply,
  webSearchQueryFor,
} from "./index.ts";

const json = (status: number, body: unknown) =>
  new Response(JSON.stringify(body), { status, headers: { "content-type": "application/json" } });

const sse = (chunks: ReadonlyArray<string>, status = 200) => {
  const encoder = new TextEncoder();
  return new Response(
    new ReadableStream({
      start(controller) {
        for (const chunk of chunks) controller.enqueue(encoder.encode(chunk));
        controller.close();
      },
    }),
    { status },
  );
};
const frame = (text: string) =>
  `data: ${JSON.stringify({ choices: [{ delta: { content: text } }] })}\n\n`;
const auth = { accessToken: "tok", orgId: "acme" };

describe("sse parser", () => {
  it("joins partial chunks and stops at [DONE]", () => {
    const parser = createSseParser();
    const whole = frame("Hel") + frame("lo") + "data: [DONE]\n\n" + frame("ignored");
    const events = [];
    for (let i = 0; i < whole.length; i += 7) events.push(...parser.push(whole.slice(i, i + 7)));
    events.push(...parser.flush());
    expect(events).toEqual([
      { kind: "delta", text: "Hel" },
      { kind: "delta", text: "lo" },
      { kind: "done" },
    ]);
  });
  it("flushes an unterminated last line and skips junk", () => {
    const parser = createSseParser();
    expect(
      parser.push(": ping\r\ndata: {bad\n" + 'data: {"choices":[{"delta":{"content":"x"}}]}'),
    ).toEqual([]);
    expect(parser.flush()).toEqual([{ kind: "delta", text: "x" }]);
  });
});

describe("models", () => {
  it("keeps chat models and drops decision models", () => {
    const models = parseChatModels({
      data: [
        { id: "enso-flash", outputs: ["text"] },
        { id: "kai-1", outputs: ["decision"], endpoint: "/v1/decisions" },
        { id: "zen6-flash" },
        { id: "", outputs: ["text"] },
      ],
    });
    expect(models.map((m) => m.id)).toEqual(["enso-flash", "zen6-flash"]);
  });
  it("sends bearer and org, and falls back to the known set when empty", async () => {
    let seen: Record<string, string> = {};
    const models = await listChatModels(auth, {
      fetch: async (_url, init) => {
        seen = init?.headers as Record<string, string>;
        return json(200, { data: [] });
      },
    });
    expect(seen.Authorization).toBe("Bearer tok");
    expect(seen["X-Org-Id"]).toBe("acme");
    expect(models.map((m) => m.id)).toContain("enso-auto");
    expect(models.map((m) => m.id)).toContain("zen7");
  });
  it("always offers Enso first, once, deduplicating aliases, and sends its id so the gateway routes", async () => {
    const listed = await listChatModels(auth, {
      fetch: async () =>
        json(200, {
          data: [
            { id: "enso-auto", outputs: ["text"] },
            { id: "enso", outputs: ["text"] },
            { id: "enso-flash", outputs: ["text"] },
          ],
        }),
    });
    expect(listed.map((m) => m.id)).toEqual(["enso-auto", "enso-flash"]);
    expect(listed[0]?.label).toBe("Enso");
    expect(withAuto([{ id: "zen6-flash", label: "zen6-flash" }]).map((m) => m.id)).toEqual([
      "enso-auto",
      "zen6-flash",
    ]);
  });
});

describe("streamChatReply", () => {
  it("streams deltas across split chunks", async () => {
    const got: string[] = [];
    const reply = await streamChatReply({
      auth,
      model: "enso-flash",
      messages: [{ role: "user", content: "hi" }],
      onDelta: (t) => got.push(t),
      options: {
        fetch: async () =>
          sse([
            frame("Hi").slice(0, 10),
            frame("Hi").slice(10),
            frame(" there"),
            "data: [DONE]\n\n",
          ]),
      },
    });
    expect(reply).toBe("Hi there");
    expect(got).toEqual(["Hi", " there"]);
  });
  it("refuses without a token and never calls the network", async () => {
    let called = false;
    const error = await streamChatReply({
      auth: { accessToken: null },
      model: "m",
      messages: [],
      onDelta: () => undefined,
      options: { fetch: async () => ((called = true), json(200, {})) },
    }).catch((e: unknown) => e);
    expect(error).toBeInstanceOf(CloudChatError);
    expect((error as CloudChatError).kind).toBe("signed-out");
    expect(called).toBe(false);
  });
  it("maps 401 to unauthorized", async () => {
    const error = await streamChatReply({
      auth,
      model: "m",
      messages: [],
      onDelta: () => undefined,
      options: { fetch: async () => json(401, {}) },
    }).catch((e: unknown) => e);
    expect((error as CloudChatError).kind).toBe("unauthorized");
  });
});

describe("controller", () => {
  const route = (threads: () => Response | Promise<Response>) => async (url: string) =>
    url.endsWith("/v1/chat/completions")
      ? sse([frame("Pong"), "data: [DONE]\n\n"])
      : url.endsWith("/v1/agents/chat/conversations")
        ? threads()
        : json(404, {});

  it("syncs the thread and continues it by id", async () => {
    const bodies: unknown[] = [];
    const chat = createCloudChatController({
      getAuth: async () => auth,
      options: {
        fetch: async (url, init) => {
          if (url.endsWith("/conversations")) bodies.push(JSON.parse(String(init?.body)));
          return route(() => json(200, { conversationId: "c1" }))(url);
        },
      },
    });
    await chat.send("Ping");
    await chat.send("Again");
    expect(chat.getState().sync).toBe("synced");
    expect(chat.getState().threadId).toBe("c1");
    expect(bodies[0]).toEqual({
      messages: [
        { role: "user", content: "Ping" },
        { role: "assistant", content: "Pong" },
      ],
    });
    expect(bodies[1]).toMatchObject({ conversationId: "c1" });
  });

  it.each([404, 500])("degrades to a local thread when sync answers %i", async (status: number) => {
    const chat = createCloudChatController({
      getAuth: async () => auth,
      options: { fetch: route(() => json(status, {})) },
    });
    await chat.send("Ping");
    const state = chat.getState();
    expect(state.messages.map((m) => m.content)).toEqual(["Ping", "Pong"]);
    expect(state.sync).toBe("local");
    expect(state.error).toBeNull();
    expect(state.sending).toBe(false);
  });

  it("degrades when sync throws", async () => {
    const chat = createCloudChatController({
      getAuth: async () => auth,
      options: { fetch: route(() => Promise.reject(new Error("offline"))) },
    });
    await chat.send("Ping");
    expect(chat.getState().messages).toHaveLength(2);
    expect(chat.getState().sync).toBe("local");
  });

  it("reports signed-out and unauthorized without losing the prompt", async () => {
    const out = createCloudChatController({ getAuth: async () => ({ accessToken: null }) });
    await out.send("Ping");
    expect(out.getState().error).toBe("signed-out");
    expect(out.getState().messages).toEqual([{ role: "user", content: "Ping" }]);

    const denied = createCloudChatController({
      getAuth: async () => auth,
      options: { fetch: async () => json(401, {}) },
    });
    await denied.send("Ping");
    expect(denied.getState().error).toBe("unauthorized");
  });
});

describe("runInCloud", () => {
  it.each([404, 501])("says unavailable on %i", async (status: number) => {
    expect(await runInCloud(auth, { fetch: async () => json(status, {}) })).toEqual({
      kind: "unavailable",
    });
  });
  it("starts a session", async () => {
    const result = await runInCloud(auth, {
      fetch: async () => json(200, { id: "s1", zap: "zap://x" }),
    });
    expect(result).toEqual({ kind: "started", sessionId: "s1" });
  });
});

const memoryStore = () => {
  const rows = new Map<string, import("./index.ts").StoredThread>();
  return {
    rows,
    load: async (_owner: string) => [...rows.values()],
    save: async (_owner: string, thread: import("./index.ts").StoredThread) =>
      void rows.set(thread.key, thread),
  };
};

describe("stream assembly", () => {
  it("grows the assistant message token by token, then settles", async () => {
    const seen: string[] = [];
    const chat = createCloudChatController({
      getAuth: async () => auth,
      options: {
        fetch: async (url) =>
          url.endsWith("/v1/chat/completions")
            ? sse([
                frame("Hel").slice(0, 12),
                frame("Hel").slice(12),
                frame("lo"),
                frame(", wor"),
                frame("ld"),
                "data: [DONE]\n\n",
              ])
            : json(404, {}),
      },
    });
    chat.subscribe(() => {
      const last = chat.getState().messages.at(-1);
      if (last?.role === "assistant") seen.push(last.content);
    });
    await chat.send("hi");
    const distinct = seen.filter((value, i) => value !== seen[i - 1]);
    expect(distinct).toEqual(["", "Hel", "Hello", "Hello, wor", "Hello, world"]);
    expect(chat.getState().sending).toBe(false);
  });
});

describe("thread persistence", () => {
  const completions = (url: string) =>
    url.endsWith("/v1/chat/completions") ? sse([frame("Pong"), "data: [DONE]\n\n"]) : null;

  it("keeps the thread on the device when sync fails, and reopens it", async () => {
    const store = memoryStore();
    const chat = createCloudChatController({
      getAuth: async () => auth,
      store,
      createKey: () => "k1",
      options: { fetch: async (url) => completions(url) ?? json(500, {}) },
    });
    await chat.send("Ping");
    expect(store.rows.get("k1")).toMatchObject({
      remoteId: null,
      title: "Ping",
      synced: 0,
      messages: [
        { role: "user", content: "Ping" },
        { role: "assistant", content: "Pong" },
      ],
    });
    const restarted = createCloudChatController({
      getAuth: async () => auth,
      store,
      options: { fetch: async () => json(404, {}) },
    });
    await restarted.loadThreads();
    expect(restarted.getState().threads.map((t) => t.title)).toEqual(["Ping"]);
    await restarted.openThread("k1");
    expect(restarted.getState().messages.map((m) => m.content)).toEqual(["Ping", "Pong"]);
  });

  it("resends turns the remote store missed once sync recovers", async () => {
    const store = memoryStore();
    let healthy = false;
    const bodies: { messages: unknown[] }[] = [];
    const chat = createCloudChatController({
      getAuth: async () => auth,
      store,
      createKey: () => "k1",
      options: {
        fetch: async (url, init) => {
          if (url.endsWith("/conversations")) {
            if (!healthy) return json(503, {});
            bodies.push(JSON.parse(String(init?.body)));
            return json(200, { conversationId: "c9" });
          }
          return completions(url) ?? json(404, {});
        },
      },
    });
    await chat.send("one");
    healthy = true;
    await chat.send("two");
    expect(bodies[0]?.messages).toHaveLength(4);
    expect(store.rows.get("k1")).toMatchObject({ remoteId: "c9", synced: 4 });
  });

  it("merges remote threads with device copies and reads a remote-only one", async () => {
    const store = memoryStore();
    await store.save("u", {
      key: "k1",
      remoteId: "c1",
      title: "Mine",
      updatedAt: 1000,
      synced: 2,
      messages: [{ role: "user", content: "a" }],
    });
    const chat = createCloudChatController({
      getAuth: async () => auth,
      store,
      options: {
        fetch: async (url) =>
          url.endsWith("/conversations")
            ? json(200, {
                conversations: [
                  { id: "c1", title: "Mine renamed", updatedAt: new Date(5000).toISOString() },
                  { id: "c2", title: "Other device", updatedAt: new Date(3000).toISOString() },
                ],
              })
            : url.endsWith("/conversations/c2")
              ? json(200, {
                  id: "c2",
                  messages: [
                    { id: "1", role: "user", content: "hey" },
                    { id: "2", role: "assistant", content: "yo" },
                  ],
                })
              : json(404, {}),
      },
    });
    await chat.loadThreads();
    expect(chat.getState().threads.map((t) => [t.key, t.title])).toEqual([
      ["k1", "Mine renamed"],
      ["c2", "Other device"],
    ]);
    await chat.openThread("c2");
    expect(chat.getState().messages.map((m) => m.content)).toEqual(["hey", "yo"]);
    expect(chat.getState().threadId).toBe("c2");
  });

  it("lists nothing, quietly, when the thread endpoint is missing", async () => {
    const chat = createCloudChatController({
      getAuth: async () => auth,
      options: { fetch: async () => json(501, {}) },
    });
    await chat.loadThreads();
    expect(chat.getState().threads).toEqual([]);
    expect(chat.getState().error).toBeNull();
  });
});

describe("thread actions", () => {
  const seeded = async () => {
    const store = memoryStore();
    await store.save("u", {
      key: "k1",
      remoteId: "c1",
      title: "Mine",
      updatedAt: 1000,
      synced: 2,
      messages: [{ role: "user", content: "a" }],
    });
    const calls: string[] = [];
    const bodies: unknown[] = [];
    // The backend keeps what a PATCH sets and lists it, as /v1/agents/chat/conversations does.
    const server = new Map<string, { title: string; updatedAt: number; pinned: boolean }>([
      ["c1", { title: "Server title", updatedAt: 5000, pinned: false }],
      ["c2", { title: "Other", updatedAt: 3000, pinned: false }],
    ]);
    const state = { online: true };
    const chat = createCloudChatController({
      getAuth: async () => auth,
      store,
      options: {
        fetch: async (url, init) => {
          const method = init?.method ?? "GET";
          calls.push(`${method} ${url.replace("https://api.hanzo.ai", "")}`);
          if (!state.online) throw new TypeError("offline");
          if (url.endsWith("/conversations"))
            return json(200, {
              conversations: [...server].map(([id, c]) => ({
                id,
                title: c.title,
                pinned: c.pinned,
                updatedAt: new Date(c.updatedAt).toISOString(),
              })),
            });
          const id = decodeURIComponent(url.split("/").pop() ?? "");
          const row = server.get(id);
          if (method === "PATCH" && row) {
            const change = JSON.parse(String(init?.body)) as { title?: string; pinned?: boolean };
            bodies.push(change);
            server.set(id, { ...row, ...change });
          }
          return json(200, {});
        },
      },
    });
    await chat.loadThreads();
    return { store, chat, calls, bodies, server, state };
  };

  it("renames locally and the remote title no longer replaces it", async () => {
    const { store, chat } = await seeded();
    await chat.renameThread("k1", "  Launch plan ");
    expect(chat.getState().threads.find((t) => t.key === "k1")?.title).toBe("Launch plan");
    expect(store.rows.get("k1")).toMatchObject({ title: "Launch plan", renamed: true });
    await chat.loadThreads();
    expect(chat.getState().threads.find((t) => t.key === "k1")?.title).toBe("Launch plan");
  });

  it("pins a remote-only thread to the top and keeps it across reloads", async () => {
    const { store, chat } = await seeded();
    await chat.pinThread("c2", true);
    expect(chat.getState().threads[0]?.key).toBe("c2");
    expect(store.rows.get("c2")).toMatchObject({ pinned: true, remoteId: "c2", messages: [] });
    await chat.loadThreads();
    expect(chat.getState().threads[0]?.key).toBe("c2");
  });

  it("sends a rename and a pin to the backend, so other devices see them", async () => {
    const { store, chat, calls, bodies, server } = await seeded();
    await chat.renameThread("k1", "Launch plan");
    await chat.pinThread("c2", true);
    expect(calls).toContain("PATCH /v1/agents/chat/conversations/c1");
    expect(bodies).toEqual([{ title: "Launch plan", pinned: false }, { pinned: true }]);
    expect(server.get("c1")?.title).toBe("Launch plan");
    expect(server.get("c2")?.pinned).toBe(true);
    expect(store.rows.get("k1")).toMatchObject({ flagsSynced: true });
    expect(chat.getState().threads.every((t) => t.flagsPending !== true)).toBe(true);
  });

  it("shows a rename and pin made on another device", async () => {
    const { chat, server } = await seeded();
    server.set("c1", { title: "Renamed elsewhere", updatedAt: 5000, pinned: false });
    server.set("c2", { title: "Other", updatedAt: 3000, pinned: true });
    await chat.loadThreads();
    const threads = chat.getState().threads;
    expect(threads[0]).toMatchObject({ key: "c2", pinned: true });
    expect(threads.find((t) => t.key === "k1")?.title).toBe("Renamed elsewhere");
  });

  it("keeps an edit made offline and sends it on the next load", async () => {
    const { store, chat, server, state } = await seeded();
    state.online = false;
    await chat.pinThread("k1", true);
    expect(store.rows.get("k1")).toMatchObject({ pinned: true, flagsSynced: false });
    state.online = true;
    // The backend still says unpinned; the unsent pin wins, then reaches it.
    await chat.loadThreads();
    expect(chat.getState().threads[0]).toMatchObject({ key: "k1", pinned: true });
    expect(server.get("c1")?.pinned).toBe(true);
    expect(store.rows.get("k1")).toMatchObject({ flagsSynced: true });
  });

  it("sends a rename stored before edits were sent", async () => {
    const store = memoryStore();
    await store.save("u", {
      key: "k1",
      remoteId: "c1",
      title: "Old rename",
      renamed: true,
      updatedAt: 1000,
      synced: 1,
      messages: [{ role: "user", content: "a" }],
    });
    const sent: unknown[] = [];
    const chat = createCloudChatController({
      getAuth: async () => auth,
      store,
      options: {
        fetch: async (url, init) => {
          if (init?.method === "PATCH") sent.push(JSON.parse(String(init.body)));
          return url.endsWith("/conversations")
            ? json(200, { conversations: [{ id: "c1", title: "Server title", pinned: false }] })
            : json(200, {});
        },
      },
    });
    await chat.loadThreads();
    expect(chat.getState().threads[0]?.title).toBe("Old rename");
    expect(sent).toEqual([{ title: "Old rename", pinned: false }]);
  });

  it("deletes: hides it, asks the backend, and stays hidden when the backend still lists it", async () => {
    const { store, chat, calls } = await seeded();
    await chat.deleteThread("k1");
    expect(chat.getState().threads.map((t) => t.key)).toEqual(["c2"]);
    expect(calls).toContain("DELETE /v1/agents/chat/conversations/c1");
    expect(store.rows.get("k1")).toMatchObject({ deleted: true });
    await chat.loadThreads();
    expect(chat.getState().threads.map((t) => t.key)).toEqual(["c2"]);
  });
});

describe("private chat", () => {
  const reply = () =>
    new Response(
      "data: " +
        JSON.stringify({ choices: [{ delta: { content: "ok" } }] }) +
        "\n\ndata: [DONE]\n\n",
      { status: 200, headers: { "content-type": "text/event-stream" } },
    );
  it("is never listed, saved or recorded, and a new conversation is normal again", async () => {
    const urls: string[] = [];
    const saved: unknown[] = [];
    const controller = createCloudChatController({
      getAuth: async () => auth,
      options: {
        fetch: async (url: string) => {
          urls.push(String(url));
          return String(url).includes("/chat/completions")
            ? reply()
            : json(200, { conversationId: "c-1" });
        },
      },
      store: { load: async () => [], save: async (_o, thread) => void saved.push(thread) },
    });
    controller.setGhost(true);
    await controller.send("secret");
    expect(controller.getState().messages.at(-1)?.content).toBe("ok");
    expect(controller.getState().threads).toEqual([]);
    expect(saved).toEqual([]);
    expect(urls.some((u) => u.includes("/agents/chat/conversations"))).toBe(false);
    controller.reset();
    expect(controller.getState().ghost).toBe(false);
    await controller.send("kept");
    expect(controller.getState().threads).toHaveLength(1);
    expect(urls.some((u) => u.includes("/agents/chat/conversations"))).toBe(true);
  });
});

describe("web search, abort, regenerate, and edit", () => {
  it("detects web search prompts and extracts a clean query", () => {
    expect(
      needsWebSearch("Search the web: latest Next.js stable version? Cite source.", "auto"),
    ).toBe(true);
    expect(needsWebSearch("hi", "auto")).toBe(false);
    expect(needsWebSearch("Write a TypeScript debounce function", "auto")).toBe(false);
    expect(needsWebSearch("Write a TypeScript debounce function", "on")).toBe(true);
    expect(needsWebSearch("Search the web: latest Next.js", "off")).toBe(false);
    expect(webSearchQueryFor("Search the web: latest Next.js stable version? Cite source.")).toBe(
      "latest Next.js stable version?",
    );
  });

  it("runs /v1/websearch and injects today's date + live results into system prompt", async () => {
    const requests: Array<{ url: string; body: Record<string, unknown> }> = [];
    const reply = await streamChatReply({
      auth,
      model: "enso-pro",
      messages: [
        { role: "user", content: "Search the web: latest Next.js stable version? Cite source." },
      ],
      webSearch: "auto",
      today: "2026-11-23",
      onDelta: () => undefined,
      options: {
        fetch: async (url, init) => {
          const body = JSON.parse(String(init?.body ?? "{}")) as Record<string, unknown>;
          requests.push({ url: String(url), body });
          if (String(url).endsWith("/v1/websearch")) {
            return json(200, {
              results: [
                {
                  title: "Next.js 16.2 Release",
                  url: "https://nextjs.org/blog/next-16-2",
                  snippet: "Next.js 16.2 is the latest stable release.",
                },
              ],
            });
          }
          return sse([frame("Next.js 16.2"), "data: [DONE]\n\n"]);
        },
      },
    });
    expect(reply).toBe("Next.js 16.2");
    expect(requests.map((r) => r.url)).toEqual([
      "https://api.hanzo.ai/v1/websearch",
      "https://api.hanzo.ai/v1/chat/completions",
    ]);
    expect(requests[0]?.body).toMatchObject({ q: "latest Next.js stable version?" });
    const completionMessages = requests[1]?.body.messages as Array<{
      role: string;
      content: string;
    }>;
    expect(completionMessages[0]?.role).toBe("system");
    expect(completionMessages[0]?.content).toContain("Today is 2026-11-23.");
    expect(completionMessages[0]?.content).toContain("Next.js 16.2 Release");
    expect(completionMessages[0]?.content).toContain("https://nextjs.org/blog/next-16-2");
  });

  it("records model on assistant replies, supports abort, regenerate, and editAndResend", async () => {
    let turn = 0;
    const controller = createCloudChatController({
      getAuth: async () => auth,
      options: {
        fetch: async (url, init) => {
          if (String(url).endsWith("/conversations")) return json(200, { conversationId: "c-9" });
          turn++;
          if (turn === 1) return sse([frame("First answer"), "data: [DONE]\n\n"]);
          if (turn === 2) return sse([frame("Regenerated answer"), "data: [DONE]\n\n"]);
          if (turn === 3) {
            return new Promise<Response>((_, reject) => {
              init?.signal?.addEventListener("abort", () => {
                const err = new Error("aborted");
                err.name = "AbortError";
                reject(err);
              });
            });
          }
          return sse([frame("Edited answer"), "data: [DONE]\n\n"]);
        },
      },
    });
    controller.selectModel("enso-pro");
    await controller.send("Hello");
    expect(controller.getState().messages).toEqual([
      { role: "user", content: "Hello" },
      { role: "assistant", content: "First answer" },
    ]);
    expect(controller.getState().messageModels[1]).toBe("enso-pro");

    await controller.regenerate();
    expect(controller.getState().messages).toEqual([
      { role: "user", content: "Hello" },
      { role: "assistant", content: "Regenerated answer" },
    ]);
    expect(controller.getState().messageModels[1]).toBe("enso-pro");

    const inflight = controller.send("Will abort");
    await Promise.resolve();
    controller.abort();
    await inflight;
    expect(controller.getState().sending).toBe(false);
    expect(controller.getState().error).toBeNull();

    await controller.editAndResend(0, "Updated question");
    expect(controller.getState().messages).toEqual([
      { role: "user", content: "Updated question" },
      { role: "assistant", content: "Edited answer" },
    ]);
    expect(controller.getState().messageModels[1]).toBe("enso-pro");
  });
});

function deferred<T>() {
  let resolve!: (value: T | PromiseLike<T>) => void;
  let reject!: (reason?: unknown) => void;
  const promise = new Promise<T>((res, rej) => {
    resolve = res;
    reject = rej;
  });
  return { promise, resolve, reject };
}

describe("busy-state queueing, steering, non-blocking navigation, and serialized persistence", () => {
  it("queues follow-up submissions in strict FIFO order while a stream is active", async () => {
    const promptsSent: string[] = [];
    const gates = [deferred<Response>(), deferred<Response>(), deferred<Response>()];
    let callIdx = 0;

    const chat = createCloudChatController({
      getAuth: async () => auth,
      createKey: () => "k-fifo",
      options: {
        fetch: async (url, init) => {
          if (String(url).endsWith("/conversations"))
            return json(200, { conversationId: "c-fifo" });
          const body = JSON.parse(String(init?.body)) as {
            messages: Array<{ role: string; content: string }>;
          };
          const lastUser = [...body.messages].reverse().find((m) => m.role === "user");
          promptsSent.push(lastUser?.content ?? "");
          return gates[callIdx++]!.promise;
        },
      },
    });

    const p1 = chat.send("first");
    const p2 = chat.send("second");
    const p3 = chat.send("third");

    expect(chat.getState().sending).toBe(true);
    expect(chat.getState().queuedTurns.map((q) => q.prompt)).toEqual(["second", "third"]);

    gates[0]!.resolve(sse([frame("reply-1"), "data: [DONE]\n\n"]));
    await p1;
    expect(promptsSent).toEqual(["first", "second"]);
    expect(chat.getState().queuedTurns.map((q) => q.prompt)).toEqual(["third"]);

    gates[1]!.resolve(sse([frame("reply-2"), "data: [DONE]\n\n"]));
    await p2;
    expect(promptsSent).toEqual(["first", "second", "third"]);
    expect(chat.getState().queuedTurns).toEqual([]);

    gates[2]!.resolve(sse([frame("reply-3"), "data: [DONE]\n\n"]));
    await p3;

    expect(chat.getState().sending).toBe(false);
    expect(chat.getState().messages).toEqual([
      { role: "user", content: "first" },
      { role: "assistant", content: "reply-1" },
      { role: "user", content: "second" },
      { role: "assistant", content: "reply-2" },
      { role: "user", content: "third" },
      { role: "assistant", content: "reply-3" },
    ]);
  });

  it("supports steer dispatch while streaming: cleanly interrupts active stream and runs steering turn next", async () => {
    const promptsSent: string[] = [];
    let callIdx = 0;

    const chat = createCloudChatController({
      getAuth: async () => auth,
      createKey: () => "k-steer",
      options: {
        fetch: async (url, init) => {
          if (String(url).endsWith("/conversations"))
            return json(200, { conversationId: "c-steer" });
          const body = JSON.parse(String(init?.body)) as {
            messages: Array<{ role: string; content: string }>;
          };
          const lastUser = [...body.messages].reverse().find((m) => m.role === "user");
          promptsSent.push(lastUser?.content ?? "");
          callIdx++;
          if (callIdx === 1) {
            return new Promise<Response>((_, reject) => {
              const onAbort = () => {
                const err = new Error("aborted");
                err.name = "AbortError";
                reject(err);
              };
              if (init?.signal?.aborted) {
                onAbort();
                return;
              }
              init?.signal?.addEventListener("abort", onAbort, { once: true });
            });
          }
          return sse([frame(`answered:${lastUser?.content}`), "data: [DONE]\n\n"]);
        },
      },
    });

    const p1 = chat.send("initial");
    await Promise.resolve();
    await Promise.resolve();
    const pQueued = chat.send("later", [], { dispatchMode: "queue" });
    const pSteer = chat.send("urgent steer", [], { dispatchMode: "steer" });

    await Promise.all([p1, pSteer, pQueued]);

    expect(promptsSent).toEqual(["initial", "urgent steer", "later"]);
    expect(chat.getState().error).toBeNull();
    expect(chat.getState().sending).toBe(false);
    expect(chat.getState().messages.at(-1)?.content).toBe("answered:later");
  });

  it("cancels a queued follow-up without stopping the active stream", async () => {
    const gate = deferred<Response>();
    const chat = createCloudChatController({
      getAuth: async () => auth,
      createKey: () => "k-cancel-q",
      options: {
        fetch: async (url) => {
          if (String(url).endsWith("/conversations")) return json(200, { conversationId: "c-cq" });
          return gate.promise;
        },
      },
    });

    const p1 = chat.send("active");
    const p2 = chat.send("drop me");
    const queuedId = chat.getState().queuedTurns[0]!.id;
    chat.cancelQueuedTurn(queuedId);
    await p2;

    expect(chat.getState().queuedTurns).toEqual([]);
    expect(chat.getState().sending).toBe(true);

    gate.resolve(sse([frame("done"), "data: [DONE]\n\n"]));
    await p1;

    expect(chat.getState().messages).toEqual([
      { role: "user", content: "active" },
      { role: "assistant", content: "done" },
    ]);
  });

  it("switches conversations while streaming without blocking or losing execution ownership", async () => {
    const store = memoryStore();
    await store.save("anonymous", {
      key: "k-b",
      remoteId: "c-b",
      title: "Thread B",
      updatedAt: 1000,
      synced: 2,
      messages: [
        { role: "user", content: "hello B" },
        { role: "assistant", content: "hi from B" },
      ],
    });
    const streamAGate = deferred<Response>();
    const streamBGate = deferred<Response>();
    const chat = createCloudChatController({
      getAuth: async () => auth,
      store,
      createKey: () => "k-a",
      options: {
        fetch: async (url, init) => {
          if (String(url).endsWith("/conversations")) {
            const body = JSON.parse(String(init?.body)) as { conversationId?: string };
            return json(200, { conversationId: body.conversationId ?? "c-a" });
          }
          const body = JSON.parse(String(init?.body)) as {
            messages: Array<{ role: string; content: string }>;
          };
          const firstUser = body.messages.find((m) => m.role === "user")?.content;
          if (firstUser === "start A") return streamAGate.promise;
          return streamBGate.promise;
        },
      },
    });
    await chat.loadThreads();

    // Start streaming on Thread A
    const sendA = chat.send("start A");
    expect(chat.getState().threadKey).toBe("k-a");
    expect(chat.getState().sending).toBe(true);
    expect(chat.getState().activeThreadKeys).toEqual(["k-a"]);

    // Switch to Thread B while A is still streaming
    await chat.openThread("k-b");
    expect(chat.getState().threadKey).toBe("k-b");
    expect(chat.getState().sending).toBe(false);
    expect(chat.getState().activeThreadKeys).toEqual(["k-a"]);
    expect(chat.getState().messages.map((m) => m.content)).toEqual(["hello B", "hi from B"]);

    // Send on Thread B concurrently while Thread A is still streaming
    const sendB = chat.send("follow-up on B");
    expect(chat.getState().sending).toBe(true);
    expect(new Set(chat.getState().activeThreadKeys)).toEqual(new Set(["k-a", "k-b"]));

    // Finish Thread A while viewing Thread B: Thread B's state must not be overwritten!
    streamAGate.resolve(sse([frame("answer A"), "data: [DONE]\n\n"]));
    await sendA;
    expect(chat.getState().threadKey).toBe("k-b");
    expect(chat.getState().threadId).toBe("c-b");
    expect(chat.getState().messages.map((m) => m.content)).toEqual([
      "hello B",
      "hi from B",
      "follow-up on B",
      "",
    ]);

    // Finish Thread B, then switch back to Thread A to verify A kept its completed reply & remote id
    streamBGate.resolve(sse([frame("answer B"), "data: [DONE]\n\n"]));
    await sendB;
    expect(chat.getState().messages.at(-1)?.content).toBe("answer B");

    await chat.openThread("k-a");
    expect(chat.getState().threadKey).toBe("k-a");
    expect(chat.getState().threadId).toBe("c-a");
    expect(chat.getState().messages).toEqual([
      { role: "user", content: "start A" },
      { role: "assistant", content: "answer A" },
    ]);
  });

  it("serializes recordTurns persistence across back-to-back turns and navigation without overlapping or duplicating conversations", async () => {
    const recordCalls: Array<{ conversationId?: string; messages: unknown[] }> = [];
    const firstRecordStarted = deferred<void>();
    const firstRecordGate = deferred<Response>();
    const secondCompletionStarted = deferred<void>();
    let recordCount = 0;
    let completionCount = 0;

    const chat = createCloudChatController({
      getAuth: async () => auth,
      createKey: () => "k-ser",
      options: {
        fetch: async (url, init) => {
          if (String(url).endsWith("/conversations")) {
            const body = JSON.parse(String(init?.body)) as {
              conversationId?: string;
              messages: unknown[];
            };
            recordCalls.push(body);
            recordCount++;
            if (recordCount === 1) {
              firstRecordStarted.resolve();
              return firstRecordGate.promise;
            }
            return json(200, { conversationId: body.conversationId ?? "c-dup" });
          }
          completionCount++;
          if (completionCount === 2) secondCompletionStarted.resolve();
          return sse([frame("pong"), "data: [DONE]\n\n"]);
        },
      },
    });

    // Turn 1 finishes streaming while recordTurns #1 is still in flight
    const p1 = chat.send("turn 1");
    await firstRecordStarted.promise;
    expect(chat.getState().sending).toBe(false);
    expect(recordCalls).toHaveLength(1);
    expect(recordCalls[0]?.conversationId).toBeUndefined();

    // Turn 2 starts & finishes streaming BEFORE recordTurns #1 resolves
    const secondSettled = deferred<void>();
    const unsubscribe = chat.subscribe(() => {
      if (!chat.getState().sending && chat.getState().messages.length === 4) {
        secondSettled.resolve();
      }
    });
    const p2 = chat.send("turn 2");
    await secondCompletionStarted.promise;
    await secondSettled.promise;
    unsubscribe();
    // recordTurns #2 must wait in syncChain for recordTurns #1 to finish first!
    expect(recordCalls).toHaveLength(1);

    // Navigate away to a fresh chat while both recordTurns settle
    chat.reset();
    expect(chat.getState().threadKey).toBeNull();
    expect(chat.getState().threadId).toBeNull();

    // Release recordTurns #1 -> assigns "c-ser" -> recordTurns #2 runs with conversationId: "c-ser" and ONLY turn 2's slice!
    firstRecordGate.resolve(json(200, { conversationId: "c-ser" }));
    await Promise.all([p1, p2]);

    expect(recordCalls).toHaveLength(2);
    expect(recordCalls[1]).toEqual({
      conversationId: "c-ser",
      messages: [
        { role: "user", content: "turn 2" },
        { role: "assistant", content: "pong" },
      ],
    });
    // Reset view was never corrupted by Thread A's late recordTurns completion
    expect(chat.getState().threadKey).toBeNull();
    expect(chat.getState().threadId).toBeNull();
    expect(chat.getState().messages).toEqual([]);
  });
});
