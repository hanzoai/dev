import { describe, expect, it, vi } from "vite-plus/test";
import { page, userEvent } from "vite-plus/test/browser";

import { render } from "../../test/render";
import { DevHome, isExecutionEnvironmentReady } from "./DevHome";
import type { DevEnvironment } from "./runtime";

const environments: DevEnvironment[] = [
  { id: "cloud", kind: "cloud", label: "Cloud", available: false, note: "Not available yet" },
];

const models = {
  data: [
    { id: "enso-flash", name: "Enso Flash", outputs: ["text"], endpoint: "/v1/chat/completions" },
    { id: "kai-1", name: "Kai 1", outputs: ["decision"], endpoint: "/v1/decisions" },
  ],
};

describe("DevHome", () => {
  it("opens on the composer with no environment, with Dev's own composer", async () => {
    vi.stubGlobal(
      "fetch",
      vi.fn(async (url: string) =>
        String(url).includes("/v1/models")
          ? Response.json(models)
          : new Response("{}", { status: 404 }),
      ),
    );
    await using _screen = await render(
      <DevHome
        cloud={{ api: "https://api.test", token: async () => "t" }}
        mode="dev"
        environments={[{ id: "cloud", kind: "cloud", label: "Cloud", available: true }]}
        environment="cloud"
        onEnvironment={() => {}}
      />,
      { router: false },
    );
    await expect.element(page.getByText("Build what's next.")).toBeVisible();
    await expect.element(page.getByTestId("composer-editor")).toBeVisible();
    await expect.element(page.getByTestId("environment-chip")).toBeVisible();
  });

  it("opens the persona picker via /persona and activates the selected org persona", async () => {
    vi.stubGlobal(
      "fetch",
      vi.fn(async (url: string) => {
        const u = String(url);
        if (u.includes("/v1/models")) return Response.json(models);
        if (u.endsWith("/v1/agents"))
          return Response.json({
            agents: [{ id: "a1", name: "dev", model: "enso", description: "Builds" }],
          });
        return new Response("{}", { status: 404 });
      }),
    );
    await using _screen = await render(
      <DevHome
        cloud={{ api: "https://api.test", token: async () => "t" }}
        mode="chat"
        environments={environments}
        environment="cloud"
        onEnvironment={() => {}}
      />,
      { router: false },
    );
    await page.getByTestId("composer-editor").click();
    await page.getByTestId("composer-editor").fill("/persona dev");
    await page.getByRole("button", { name: /submit message/i }).click();
    await expect.element(page.getByTestId("active-persona-banner")).toBeVisible();
  });

  it("offers a web-search toggle in chat mode, off until pressed", async () => {
    vi.stubGlobal(
      "fetch",
      vi.fn(async (url: string) =>
        String(url).includes("/v1/models")
          ? Response.json(models)
          : new Response("{}", { status: 404 }),
      ),
    );
    await using _screen = await render(
      <DevHome
        cloud={{ api: "https://api.test", token: async () => "t" }}
        mode="chat"
        environments={environments}
        environment={null}
        onEnvironment={() => {}}
      />,
      { router: false },
    );
    await page.getByTestId("composer-editor").click();
    const webSearch = page.getByTestId("web-search-toggle");
    await expect.element(webSearch).toBeVisible();
    await expect.element(webSearch).toHaveAttribute("aria-pressed", "false");
    await webSearch.click();
    await expect.element(webSearch).toHaveAttribute("aria-pressed", "true");
    await webSearch.click();
    await expect.element(webSearch).toHaveAttribute("aria-pressed", "false");
  });

  it("sends a turn in Cloud with no environment: Enter and the Send button POST a chat completion with the bearer, and no environment is discovered", async () => {
    const posts: Array<{ url: string; auth: string | null; body: unknown }> = [];
    const wellKnown: string[] = [];
    vi.stubGlobal(
      "fetch",
      vi.fn(async (url: string, init?: RequestInit) => {
        const u = String(url);
        if (u.includes(".well-known/hanzo/environment")) wellKnown.push(u);
        if (u.includes("/v1/models")) return Response.json(models);
        if (u.endsWith("/v1/chat/completions")) {
          const headers = new Headers(init?.headers as HeadersInit);
          posts.push({
            url: u,
            auth: headers.get("authorization"),
            body: JSON.parse(String(init?.body)),
          });
          return new Response(
            'data: {"choices":[{"delta":{"content":"ok"}}]}\n\ndata: [DONE]\n\n',
            {
              headers: { "content-type": "text/event-stream" },
            },
          );
        }
        return new Response("{}", { status: 404 });
      }),
    );
    await using _screen = await render(
      <DevHome
        cloud={{ api: "https://api.test", token: async () => "iam-token" }}
        mode="chat"
        environments={environments}
        environment="cloud"
        onEnvironment={() => {}}
      />,
      { router: false },
    );
    await page.getByTestId("composer-editor").click();
    await page.getByTestId("composer-editor").fill("Reply with ok");
    await page.getByRole("button", { name: /submit message/i }).click();
    await vi.waitFor(() => expect(posts).toHaveLength(1));
    expect(posts[0]?.auth).toBe("Bearer iam-token");
    expect(wellKnown).toEqual([]);
  });

  it("sends a turn in Cloud with no environment: Enter POSTs a chat completion with the bearer, and no environment is discovered", async () => {
    const posts: Array<{ url: string; auth: string | null; body: unknown }> = [];
    const wellKnown: string[] = [];
    vi.stubGlobal(
      "fetch",
      vi.fn(async (url: string, init?: RequestInit) => {
        const u = String(url);
        if (u.includes(".well-known/hanzo/environment")) wellKnown.push(u);
        if (u.includes("/v1/models")) return Response.json(models);
        if (u.endsWith("/v1/chat/completions")) {
          const headers = new Headers(init?.headers as HeadersInit);
          posts.push({
            url: u,
            auth: headers.get("authorization"),
            body: JSON.parse(String(init?.body)),
          });
          return new Response(
            'data: {"choices":[{"delta":{"content":"ok"}}]}\n\ndata: [DONE]\n\n',
            {
              headers: { "content-type": "text/event-stream" },
            },
          );
        }
        return new Response("{}", { status: 404 });
      }),
    );
    await using _screen = await render(
      <DevHome
        cloud={{ api: "https://api.test", token: async () => "iam-token" }}
        mode="chat"
        environments={environments}
        environment="cloud"
        onEnvironment={() => {}}
      />,
      { router: false },
    );
    await page.getByTestId("composer-editor").click();
    await page.getByTestId("composer-editor").fill("Reply with ok");
    await userEvent.keyboard("{Enter}");
    await vi.waitFor(() => expect(posts).toHaveLength(1));
    expect(posts[0]?.auth).toBe("Bearer iam-token");
    expect(wellKnown).toEqual([]);
  });

  it("respects Shift+Enter newline and ignores IME composing Enter without submitting", async () => {
    const posts: unknown[] = [];
    vi.stubGlobal(
      "fetch",
      vi.fn(async (url: string, init?: RequestInit) => {
        const u = String(url);
        if (u.includes("/v1/models")) return Response.json(models);
        if (u.endsWith("/v1/chat/completions")) {
          posts.push(JSON.parse(String(init?.body)));
          return new Response(
            'data: {"choices":[{"delta":{"content":"ok"}}]}\n\ndata: [DONE]\n\n',
            { headers: { "content-type": "text/event-stream" } },
          );
        }
        return new Response("{}", { status: 404 });
      }),
    );
    await using _screen = await render(
      <DevHome
        cloud={{ api: "https://api.test/ime-shift", token: async () => "t" }}
        mode="chat"
        environments={environments}
        environment="cloud"
        onEnvironment={() => {}}
      />,
      { router: false },
    );
    const editor = page.getByTestId("composer-editor");
    await editor.click();
    await editor.fill("Line 1");
    await userEvent.keyboard("{Shift>}{Enter}{/Shift}");
    await userEvent.keyboard("Line 2");
    expect(posts).toHaveLength(0);

    // IME composing Enter (isComposing / keyCode 229) must not dispatch
    const el = document.querySelector('[data-testid="composer-editor"]')!;
    el.dispatchEvent(
      new KeyboardEvent("keydown", {
        key: "Enter",
        keyCode: 229,
        isComposing: true,
        bubbles: true,
        cancelable: true,
      }),
    );
    expect(posts).toHaveLength(0);
  });

  it("queues a follow-up from HomeComposer while a turn is actively streaming", async () => {
    let releaseFirst!: () => void;
    const prompts: string[] = [];
    let call = 0;
    vi.stubGlobal(
      "fetch",
      vi.fn(async (url: string, init?: RequestInit) => {
        const u = String(url);
        if (u.includes("/v1/models")) return Response.json(models);
        if (u.endsWith("/v1/chat/completions")) {
          const body = JSON.parse(String(init?.body)) as {
            messages: Array<{ role: string; content: string }>;
          };
          const lastUser = [...body.messages].reverse().find((m) => m.role === "user");
          prompts.push(lastUser?.content ?? "");
          call++;
          if (call === 1) {
            return new Promise<Response>((resolve) => {
              releaseFirst = () =>
                resolve(
                  new Response(
                    'data: {"choices":[{"delta":{"content":"first-done"}}]}\n\ndata: [DONE]\n\n',
                    { headers: { "content-type": "text/event-stream" } },
                  ),
                );
            });
          }
          return new Response(
            'data: {"choices":[{"delta":{"content":"second-done"}}]}\n\ndata: [DONE]\n\n',
            { headers: { "content-type": "text/event-stream" } },
          );
        }
        return new Response("{}", { status: 404 });
      }),
    );
    await using _screen = await render(
      <DevHome
        cloud={{ api: "https://api.test/queue-stream", token: async () => "t" }}
        mode="chat"
        environments={environments}
        environment="cloud"
        onEnvironment={() => {}}
      />,
      { router: false },
    );
    const editor = page.getByTestId("composer-editor");
    await editor.click();
    await editor.fill("First turn");
    await userEvent.keyboard("{Enter}");
    await vi.waitFor(() => expect(prompts).toEqual(["First turn"]));

    // While first turn is still streaming, composer accepts a follow-up (queued via Mod+Enter or click)
    await editor.click();
    await editor.fill("Second queued turn");
    await page.getByRole("button", { name: /queue message|steer message/i }).click({
      modifiers: ["ControlOrMeta"],
    });
    await expect.element(page.getByTestId("queued-followups")).toBeVisible();
    await expect.element(page.getByText("Second queued turn")).toBeVisible();

    releaseFirst();
    await vi.waitFor(() => expect(prompts).toEqual(["First turn", "Second queued turn"]));
    await expect.element(page.getByText("second-done")).toBeVisible();
  });

  it("does not clear draft before async attachment upload completes and preserves draft + per-file errors on partial upload failure", async () => {
    const { useComposerDraftStore } = await import("../composerDraftStore");
    const { draftTargetForConversation } = await import("./homeChat");
    const draftTarget = draftTargetForConversation(null);

    let releaseUpload!: () => void;
    const completions: unknown[] = [];
    vi.stubGlobal(
      "fetch",
      vi.fn(async (url: string, init?: RequestInit) => {
        const u = String(url);
        if (u.startsWith("data:")) {
          return new Response(new Uint8Array([1, 2, 3]), {
            headers: { "content-type": "application/pdf" },
          });
        }
        if (u.includes("/v1/models")) return Response.json(models);
        if (u.endsWith("/v1/s3/buckets"))
          return Response.json({ buckets: [{ name: "workspace" }] });
        if (u.includes("/objects")) {
          const body = JSON.parse(String(init?.body)) as { key: string };
          return Response.json({ url: `https://upload.test/${body.key}` });
        }
        if (u.startsWith("https://upload.test/")) {
          if (u.includes("bad.pdf")) {
            return new Promise<Response>((resolve) => {
              releaseUpload = () => resolve(new Response("boom", { status: 500 }));
            });
          }
          return new Response("", { status: 200 });
        }
        if (u.endsWith("/v1/knowledge/files")) {
          return Response.json({
            id: "wf-good",
            name: "good.pdf",
            type: "application/pdf",
            size: 3,
            status: "ready",
          });
        }
        if (u.endsWith("/v1/chat/completions")) {
          completions.push(init?.body);
          return new Response(
            'data: {"choices":[{"delta":{"content":"ok"}}]}\n\ndata: [DONE]\n\n',
            {
              headers: { "content-type": "text/event-stream" },
            },
          );
        }
        return new Response("{}", { status: 404 });
      }),
    );

    await using _screen = await render(
      <DevHome
        cloud={{ api: "https://api.test/partial-upload", token: async () => "t" }}
        mode="chat"
        environments={environments}
        environment="cloud"
        onEnvironment={() => {}}
      />,
      { router: false },
    );

    await expect.element(page.getByTestId("composer-editor")).toBeVisible();
    await page.getByTestId("composer-editor").click();
    const store = useComposerDraftStore.getState();
    store.setPrompt(draftTarget, "Keep this draft text");
    store.addFiles(draftTarget, [
      {
        type: "file",
        id: "f-good",
        name: "good.pdf",
        mimeType: "application/pdf",
        sizeBytes: 3,
        file: new File([new Uint8Array([1, 2, 3])], "good.pdf", { type: "application/pdf" }),
      },
      {
        type: "file",
        id: "f-bad",
        name: "bad.pdf",
        mimeType: "application/pdf",
        sizeBytes: 3,
        file: new File([new Uint8Array([1, 2, 3])], "bad.pdf", { type: "application/pdf" }),
      },
    ]);

    await page.getByRole("button", { name: /submit message/i }).click();

    // While upload is still in flight, draft text must NOT have been cleared prematurely!
    await vi.waitFor(() => expect(releaseUpload).toBeDefined());
    expect(useComposerDraftStore.getState().getComposerDraft(draftTarget)?.prompt).toBe(
      "Keep this draft text",
    );

    // Fail bad.pdf upload -> draft text + surviving files remain intact, error banner names bad.pdf, no completion posted
    releaseUpload();
    const errorBanner = page.getByTestId("composer-attachment-errors");
    await expect.element(errorBanner).toBeVisible();
    await expect
      .element(errorBanner.getByRole("listitem"))
      .toHaveTextContent("bad.pdf: The store answered 500");
    expect(useComposerDraftStore.getState().getComposerDraft(draftTarget)?.prompt).toBe(
      "Keep this draft text",
    );
    expect(useComposerDraftStore.getState().getComposerDraft(draftTarget)?.files).toHaveLength(2);
    expect(completions).toHaveLength(0);

    // Clean up draft store after test
    useComposerDraftStore.getState().clearComposerContent(draftTarget);
  });

  it("separates selected conversation state from active streaming ownership and restores per-thread drafts", async () => {
    let releaseA!: () => void;
    let threadASynced = false;
    vi.stubGlobal(
      "fetch",
      vi.fn(async (url: string, init?: RequestInit) => {
        const u = String(url);
        if (u.includes("/v1/models")) return Response.json(models);
        if (u.endsWith("/v1/agents/chat/conversations")) {
          if (init?.method === "POST") {
            threadASynced = true;
            return Response.json({ conversationId: "c-stream-a" });
          }
          return Response.json({
            conversations: [
              { id: "c-other-b", title: "Thread B", updatedAt: new Date(2000).toISOString() },
            ],
          });
        }
        if (u.endsWith("/v1/agents/chat/conversations/c-other-b")) {
          return Response.json({
            id: "c-other-b",
            messages: [
              { id: "m1", role: "user", content: "Existing B question" },
              { id: "m2", role: "assistant", content: "Existing B answer" },
            ],
          });
        }
        if (u.endsWith("/v1/chat/completions")) {
          return new Promise<Response>((resolve) => {
            releaseA = () =>
              resolve(
                new Response(
                  'data: {"choices":[{"delta":{"content":"Streamed A final"}}]}\n\ndata: [DONE]\n\n',
                  { headers: { "content-type": "text/event-stream" } },
                ),
              );
          });
        }
        return new Response("{}", { status: 404 });
      }),
    );

    const cloud = { api: "https://api.test/thread-switch", token: async () => "t" };
    let threadARef: string | null = null;
    await using screen = await render(
      <DevHome
        cloud={cloud}
        mode="chat"
        environments={environments}
        environment="cloud"
        conversation={null}
        onConversation={(ref) => {
          threadARef = ref;
        }}
        onEnvironment={() => {}}
      />,
      { router: false },
    );

    // Start streaming on Thread A
    const editor = page.getByTestId("composer-editor");
    await editor.click();
    await editor.fill("Start A stream");
    await userEvent.keyboard("{Enter}");
    await vi.waitFor(() => expect(releaseA).toBeDefined());
    await vi.waitFor(() => expect(threadARef).not.toBeNull());

    // Type an unsent draft on Thread A while it is still streaming
    await editor.click();
    await editor.fill("Unsent draft for A");

    // Switch to Thread B while A is still streaming
    await screen.rerender(
      <DevHome
        cloud={cloud}
        mode="chat"
        environments={environments}
        environment="cloud"
        conversation="c-other-b"
        onConversation={() => {}}
        onEnvironment={() => {}}
      />,
    );
    await expect.element(page.getByText("Existing B answer")).toBeVisible();
    await expect.element(editor).not.toHaveTextContent("Unsent draft for A");

    // Type a distinct draft on Thread B
    await editor.click();
    await editor.fill("Unsent draft for B");

    // Complete Thread A's stream while viewing Thread B: Thread B must stay clean
    releaseA();
    await vi.waitFor(() => expect(threadASynced).toBe(true));
    await expect.element(page.getByText("Existing B answer")).toBeVisible();
    await expect.element(editor).toHaveTextContent("Unsent draft for B");

    // Switch back to Thread A: A's completed stream AND A's unsent draft are both restored!
    await screen.rerender(
      <DevHome
        cloud={cloud}
        mode="chat"
        environments={environments}
        environment="cloud"
        conversation={threadARef}
        onConversation={() => {}}
        onEnvironment={() => {}}
      />,
    );
    await expect.element(page.getByText("Streamed A final")).toBeVisible();
    await expect.element(editor).toHaveTextContent("Unsent draft for A");
  });

  it("never silently falls back to ordinary cloud chat in dev mode when handoff conditions are unsatisfied", async () => {
    const completions: unknown[] = [];
    const handoffs: Array<{ envId: string; prompt: string }> = [];
    vi.stubGlobal(
      "fetch",
      vi.fn(async (url: string, init?: RequestInit) => {
        const u = String(url);
        if (u.includes("/v1/models")) return Response.json(models);
        if (u.endsWith("/v1/chat/completions")) {
          completions.push(JSON.parse(String(init?.body)));
          return new Response(
            'data: {"choices":[{"delta":{"content":"cloud-opt-in"}}]}\n\ndata: [DONE]\n\n',
            { headers: { "content-type": "text/event-stream" } },
          );
        }
        return new Response("{}", { status: 404 });
      }),
    );

    const machineEnv: DevEnvironment = {
      id: "mac-1",
      kind: "machine",
      label: "Studio Mac",
      available: true,
    };
    const devEnvs: DevEnvironment[] = [
      {
        id: "cloud",
        kind: "cloud",
        label: "Cloud",
        available: false,
        note: "Cloud sandbox not available yet",
      },
      machineEnv,
    ];
    const selectedEnvs: string[] = [];

    await using _screen = await render(
      <DevHome
        cloud={{ api: "https://api.test/dev-handoff", token: async () => "t" }}
        mode="dev"
        environments={devEnvs}
        environment="cloud"
        onEnvironment={(id) => selectedEnvs.push(id)}
        onHandoff={(env, prompt) => {
          handoffs.push({ envId: env.id, prompt });
        }}
      />,
      { router: false },
    );

    // Submit in Dev mode while Cloud is unavailable: MUST NOT fall back to /v1/chat/completions!
    const editor = page.getByTestId("composer-editor");
    await editor.click();
    await editor.fill("Fix failing unit tests");
    await userEvent.keyboard("{Enter}");

    await expect.element(page.getByTestId("dev-handoff-notice")).toBeVisible();
    expect(completions).toHaveLength(0);
    expect(handoffs).toHaveLength(0);
    // Draft is preserved in composer
    await expect.element(editor).toHaveTextContent("Fix failing unit tests");

    // Clicking "Run on Studio Mac" selects the ready machine and hands off cleanly without cloud chat
    await page.getByRole("button", { name: /run on studio mac/i }).click();
    expect(selectedEnvs).toEqual(["mac-1"]);
    expect(handoffs).toEqual([{ envId: "mac-1", prompt: "Fix failing unit tests" }]);
    expect(completions).toHaveLength(0);
  });

  it("treats available Cloud environment as ready in isExecutionEnvironmentReady and triggers on-demand Cloud handoff before runtime is pre-leased", async () => {
    expect(isExecutionEnvironmentReady(null)).toBe(false);
    expect(
      isExecutionEnvironmentReady({
        id: "cloud",
        kind: "cloud",
        label: "Cloud",
        available: false,
      }),
    ).toBe(false);
    expect(
      isExecutionEnvironmentReady({
        id: "cloud",
        kind: "cloud",
        label: "Cloud",
        available: true,
      }),
    ).toBe(true);
    expect(
      isExecutionEnvironmentReady({
        id: "mac-1",
        kind: "machine",
        label: "Studio Mac",
        available: true,
      }),
    ).toBe(true);

    const completions: unknown[] = [];
    const handoffs: Array<{ envId: string; kind: string; prompt: string }> = [];
    let failLease = false;
    vi.stubGlobal(
      "fetch",
      vi.fn(async (url: string, init?: RequestInit) => {
        const u = String(url);
        if (u.includes("/v1/models")) return Response.json(models);
        if (u.endsWith("/v1/chat/completions")) {
          completions.push(JSON.parse(String(init?.body)));
          return new Response("data: [DONE]\n\n", {
            headers: { "content-type": "text/event-stream" },
          });
        }
        return new Response("{}", { status: 404 });
      }),
    );

    const cloudEnv: DevEnvironment = {
      id: "cloud",
      kind: "cloud",
      label: "Cloud",
      available: true,
    };

    await using _screen = await render(
      <DevHome
        cloud={{ api: "https://api.test/cloud-cell-handoff", token: async () => "t" }}
        mode="dev"
        environments={[cloudEnv]}
        environment="cloud"
        onEnvironment={() => {}}
        onHandoff={async (env, prompt) => {
          if (failLease) throw new Error("Cloud cell quota reached");
          handoffs.push({ envId: env.id, kind: env.kind, prompt });
        }}
      />,
      { router: false },
    );

    const editor = page.getByTestId("composer-editor");
    await editor.click();
    await editor.fill("Bootstrap cloud sandbox repo");
    await userEvent.keyboard("{Enter}");

    await vi.waitFor(() =>
      expect(handoffs).toEqual([
        { envId: "cloud", kind: "cloud", prompt: "Bootstrap cloud sandbox repo" },
      ]),
    );
    expect(completions).toHaveLength(0);

    // When on-demand Cloud cell lease rejects, DevHome surfaces the handoff notice and preserves draft
    failLease = true;
    await editor.click();
    await editor.fill("Retry when quota full");
    await userEvent.keyboard("{Enter}");

    await expect.element(page.getByTestId("dev-handoff-notice")).toBeVisible();
    await expect.element(page.getByText("Cloud cell quota reached")).toBeVisible();
    await expect.element(editor).toHaveTextContent("Retry when quota full");
    expect(completions).toHaveLength(0);
  });

  it("preserves draft and offers uncertain-submission recovery when submission fails ambiguously", async () => {
    let failToken = true;
    const completions: unknown[] = [];
    vi.stubGlobal(
      "fetch",
      vi.fn(async (url: string, init?: RequestInit) => {
        const u = String(url);
        if (u.includes("/v1/models")) return Response.json(models);
        if (u.endsWith("/v1/chat/completions")) {
          completions.push(JSON.parse(String(init?.body)));
          return new Response(
            'data: {"choices":[{"delta":{"content":"recovered"}}]}\n\ndata: [DONE]\n\n',
            {
              headers: { "content-type": "text/event-stream" },
            },
          );
        }
        return new Response("{}", { status: 404 });
      }),
    );

    await using _screen = await render(
      <DevHome
        cloud={{
          api: "https://api.test/uncertain-recovery",
          token: async () => {
            if (failToken) throw new Error("Token fetch timed out");
            return "fresh-token";
          },
        }}
        mode="chat"
        environments={environments}
        environment="cloud"
        onEnvironment={() => {}}
      />,
      { router: false },
    );

    const editor = page.getByTestId("composer-editor");
    await editor.click();
    await editor.fill("Important prompt");
    await userEvent.keyboard("{Enter}");

    // Uncertain recovery banner appears and draft text is preserved
    await expect.element(page.getByTestId("composer-uncertain-recovery")).toBeVisible();
    await expect.element(editor).toHaveTextContent("Important prompt");
    expect(completions).toHaveLength(0);

    // Pressing Enter again while uncertain recovery is active must NOT double-send
    failToken = false;
    await editor.click();
    await userEvent.keyboard("{Enter}");
    expect(completions).toHaveLength(0);

    // Clicking explicit "Retry send" clears the lock and sends once
    await page.getByRole("button", { name: /retry send/i }).click();
    await vi.waitFor(() => expect(completions).toHaveLength(1));
    await expect.element(page.getByText("recovered")).toBeVisible();
  });

  it("allows explicit opt-in to Cloud chat from Dev handoff notice only when the user clicks it", async () => {
    const completions: unknown[] = [];
    vi.stubGlobal(
      "fetch",
      vi.fn(async (url: string, init?: RequestInit) => {
        const u = String(url);
        if (u.includes("/v1/models")) return Response.json(models);
        if (u.endsWith("/v1/chat/completions")) {
          completions.push(JSON.parse(String(init?.body)));
          return new Response(
            'data: {"choices":[{"delta":{"content":"explicit-cloud"}}]}\n\ndata: [DONE]\n\n',
            {
              headers: { "content-type": "text/event-stream" },
            },
          );
        }
        return new Response("{}", { status: 404 });
      }),
    );

    await using _screen = await render(
      <DevHome
        cloud={{ api: "https://api.test/dev-explicit-cloud", token: async () => "t" }}
        mode="dev"
        environments={[
          {
            id: "cloud",
            kind: "cloud",
            label: "Cloud",
            available: false,
            note: "Cloud sandbox offline",
          },
        ]}
        environment="cloud"
        onEnvironment={() => {}}
      />,
      { router: false },
    );

    const editor = page.getByTestId("composer-editor");
    await editor.click();
    await editor.fill("Investigate crash");
    await userEvent.keyboard("{Enter}");

    await expect.element(page.getByTestId("dev-handoff-notice")).toBeVisible();
    await expect.element(page.getByText("Cloud sandbox offline")).toBeVisible();
    expect(completions).toHaveLength(0);

    await page.getByRole("button", { name: /send in cloud chat instead/i }).click();
    await vi.waitFor(() => expect(completions).toHaveLength(1));
    await expect.element(page.getByText("explicit-cloud")).toBeVisible();
  });

  it("renders inline A2UI 1.0 surfaces in assistant replies and dispatches clicked actions as a follow-up turn", async () => {
    const a2uiPayload = JSON.stringify({
      version: "v1.0",
      createSurface: {
        surfaceId: "release-card",
        root: "card",
        components: [
          { id: "card", component: "Card", title: "Release 4.2.6", children: ["btn"] },
          {
            id: "btn",
            component: "Button",
            label: "Confirm deploy",
            action: { event: { name: "deploy.confirm", context: { env: "prod" } } },
          },
        ],
      },
    });
    const assistantReply = `Please confirm:\n\n\`\`\`a2ui\n${a2uiPayload}\n\`\`\``;
    const completions: Array<{ messages?: Array<{ role: string; content: string }> }> = [];
    vi.stubGlobal(
      "fetch",
      vi.fn(async (url: string, init?: RequestInit) => {
        const u = String(url);
        if (u.includes("/v1/models")) return Response.json(models);
        if (u.endsWith("/v1/chat/completions")) {
          const body = JSON.parse(String(init?.body)) as {
            messages?: Array<{ role: string; content: string }>;
          };
          completions.push(body);
          const reply = completions.length === 1 ? assistantReply : "Deployment started.";
          return new Response(
            `data: ${JSON.stringify({ choices: [{ delta: { content: reply } }] })}\n\ndata: [DONE]\n\n`,
            { headers: { "content-type": "text/event-stream" } },
          );
        }
        return new Response("{}", { status: 404 });
      }),
    );

    await using _screen = await render(
      <DevHome
        cloud={{ api: "https://api.test/a2ui-roundtrip", token: async () => "t" }}
        mode="chat"
        environments={environments}
        environment="cloud"
        onEnvironment={() => {}}
      />,
      { router: false },
    );

    const editor = page.getByTestId("composer-editor");
    await editor.click();
    await editor.fill("Prepare release");
    await userEvent.keyboard("{Enter}");

    const actionButton = page.getByRole("button", { name: "Confirm deploy" });
    await expect.element(actionButton).toBeVisible();
    await actionButton.click();

    await vi.waitFor(() => expect(completions).toHaveLength(2));
    const lastUserMessage = completions[1]?.messages?.filter((m) => m.role === "user").at(-1);
    expect(lastUserMessage?.content).toContain(
      '[A2UI Action "deploy.confirm" on surface "release-card"]',
    );
    expect(lastUserMessage?.content).toContain("env: prod");
    await expect.element(page.getByText("Deployment started.")).toBeVisible();
  });

  it("seeds the composer instead of auto-submitting when clicking an incomplete starter prompt chip", async () => {
    const completions: Array<{ messages?: Array<{ role: string; content: string }> }> = [];
    const handoffs: Array<{ prompt: string }> = [];
    vi.stubGlobal(
      "fetch",
      vi.fn(async (url: string, init?: RequestInit) => {
        const u = String(url);
        if (u.includes("/v1/models")) return Response.json(models);
        if (u.endsWith("/v1/chat/completions")) {
          completions.push(JSON.parse(String(init?.body)));
          return new Response(
            'data: {"choices":[{"delta":{"content":"ok"}}]}\n\ndata: [DONE]\n\n',
            { headers: { "content-type": "text/event-stream" } },
          );
        }
        return new Response("{}", { status: 404 });
      }),
    );

    await using _screen = await render(
      <DevHome
        cloud={{ api: "https://api.test/starter-chip-seed", token: async () => "t" }}
        mode="dev"
        environments={[{ id: "cloud", kind: "cloud", label: "Cloud", available: true }]}
        environment="cloud"
        onEnvironment={() => {}}
        onHandoff={(_env, prompt) => {
          handoffs.push({ prompt });
        }}
      />,
      { router: false },
    );

    await page.getByRole("button", { name: "Research & prototype" }).click();
    expect(completions).toHaveLength(0);
    expect(handoffs).toHaveLength(0);

    const editor = page.getByTestId("composer-editor");
    await expect
      .element(editor)
      .toHaveTextContent(
        "Compare architectural trade-offs with citations and prototype the cleanest solution for",
      );

    await userEvent.keyboard("rate limiting{Enter}");
    await vi.waitFor(() => expect(handoffs).toHaveLength(1));
    expect(handoffs[0]?.prompt).toBe(
      "Compare architectural trade-offs with citations and prototype the cleanest solution for rate limiting",
    );
  });
});
