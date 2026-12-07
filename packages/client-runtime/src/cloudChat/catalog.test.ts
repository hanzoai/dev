import { describe, expect, it } from "vite-plus/test";

import {
  cloudChatAcceptsInput,
  cloudChatDriver,
  parseChatModels,
  toWireMessage,
  cloudChatEffort,
  cloudChatProviders,
  cloudChatSelection,
  createCloudChatController,
} from "./index.ts";

describe("cloud chat catalog", () => {
  it("groups catalog models by provider and gives Hanzo's the full 7-level effort panel", () => {
    const providers = cloudChatProviders([
      { id: "enso-flash", label: "Enso Flash" },
      { id: "enso-free", label: "Enso Free" },
      { id: "hanzo/enso-free", label: "Enso Free" },
      { id: "claude-sonnet", label: "Claude Sonnet" },
      { id: "gpt-5", label: "GPT 5" },
    ]);
    expect(providers.map((p) => p.driver)).toEqual(["hanzo", "claudeAgent", "codex"]);
    expect(providers[0]?.models.map((m) => m.slug)).toEqual(["enso-flash"]);
    const reasoning = providers[0]?.models[0]?.capabilities?.optionDescriptors?.[0];
    expect(reasoning?.id).toBe("reasoningEffort");
    expect(reasoning?.type === "select" ? reasoning.options.map((o) => o.id) : []).toEqual([
      "off",
      "minimal",
      "low",
      "medium",
      "high",
      "xhigh",
      "max",
    ]);
    expect(providers[1]?.models[0]?.capabilities).toBeNull();
  });

  it("excludes retired Enso Free entries when parsing /v1/models", () => {
    const parsed = parseChatModels({
      data: [
        { id: "enso-auto", name: "Enso Auto" },
        { id: "enso-free", name: "Enso Free" },
        { id: "hanzo/enso-free", name: "Enso Free" },
        { id: "enso_free", name: "Enso Free" },
        { id: "custom-free", name: "Enso Free" },
        { id: "enso-flash", name: "Enso Flash" },
      ],
    });
    expect(parsed.map((m) => m.id)).toEqual(["enso-auto", "enso-flash"]);
  });

  it("round-trips effort through the selection", () => {
    expect(cloudChatDriver({ id: "claude-opus", label: "" })).toBe("claudeAgent");
    const picked = cloudChatSelection([{ id: "enso", label: "Enso" }], "enso", "high");
    expect(cloudChatEffort(picked)).toBe("high");
    expect(cloudChatSelection([], "claude-opus", "high").options).toBeUndefined();
  });

  it("sends the chosen effort with the reply request", async () => {
    let body: unknown;
    const controller = createCloudChatController({
      getAuth: async () => ({ accessToken: "t" }),
      options: {
        fetch: async (url, init) => {
          if (String(url).endsWith("/v1/chat/completions")) body = JSON.parse(String(init?.body));
          return new Response("data: [DONE]\n\n", { status: 200 });
        },
      },
    });
    controller.selectModel("enso", "high");
    await controller.send("hi");
    expect(body).toMatchObject({ model: "enso", reasoning_effort: "high" });
  });

  it("groups by the catalog's owner, falling back to the id only when it names none", () => {
    const providers = cloudChatProviders([
      { id: "claude-x", label: "Claude X", provider: "hanzo" },
      { id: "gemini-3", label: "Gemini 3", provider: "Google" },
      { id: "mistral-large", label: "Mistral Large", provider: "Mistral" },
      { id: "gpt-5", label: "GPT 5", provider: "openai" },
      { id: "grok-4", label: "Grok 4" },
    ]);
    expect(providers.map((p) => [p.driver, p.models.map((m) => m.slug)])).toEqual([
      ["hanzo", ["claude-x"]],
      ["antigravity", ["gemini-3"]],
      ["mistral", ["mistral-large"]],
      ["codex", ["gpt-5"]],
      ["grok", ["grok-4"]],
    ]);
    expect(providers[0]?.displayName).toBeUndefined();
    expect(providers[1]?.displayName).toBeUndefined();
    expect(providers[2]?.displayName).toBe("Mistral");
  });

  it("maps Zoo Labs Zen 7 models to the zoo driver with reasoning capabilities", () => {
    const providers = cloudChatProviders([
      { id: "enso-auto", label: "Enso", provider: "hanzo" },
      { id: "zen7", label: "Zen 7", provider: "zenlm" },
      { id: "zen7-coder", label: "Zen 7 Coder" },
    ]);
    expect(providers.map((p) => [p.driver, p.models.map((m) => m.slug)])).toEqual([
      ["hanzo", ["enso-auto"]],
      ["zoo", ["zen7", "zen7-coder"]],
    ]);
    expect(providers[1]?.models[0]?.capabilities?.optionDescriptors?.[0]?.id).toBe(
      "reasoningEffort",
    );
  });

  it("orders unifiedCloud tabs as Zoo Labs (after Enso) -> Local Private AI (Qwen) -> Hanzo Cloud", () => {
    const providers = cloudChatProviders(
      [
        { id: "enso-auto", label: "Enso", provider: "hanzo" },
        { id: "zen7", label: "Zen 7", provider: "zenlm" },
        { id: "qwen4:35b-a3b", label: "Qwen4 35B (Local)", provider: "local" },
        { id: "claude-opus-4-6", label: "Claude Opus 4.6", provider: "anthropic" },
      ],
      [],
      { unifiedCloud: true, includeLocal: true },
    );
    expect(providers.map((p) => [p.driver, p.displayName])).toEqual([
      ["zoo", "Zoo Labs"],
      ["local", "Devices · Local Private AI (Qwen)"],
      ["hanzo", "Hanzo Cloud"],
    ]);
    expect(providers[1]?.models.map((m) => m.slug)).toEqual(["qwen4:35b-a3b"]);
    expect(
      cloudChatSelection([{ id: "zen7", label: "Zen 7", provider: "zenlm" }], "zen7", null, {
        unifiedCloud: true,
      }).instanceId,
    ).toBe("zoo");
  });

  it("reads owner and input modalities from the catalog", () => {
    const [vision, plain, unknown] = parseChatModels({
      data: [
        { id: "a", owned_by: "anthropic", inputs: ["text", "image"] },
        { id: "b", provider: "xai", architecture: { input_modalities: ["text"] } },
        { id: "c" },
      ],
    });
    expect(vision).toMatchObject({ provider: "anthropic", inputs: ["text", "image"] });
    expect(plain).toMatchObject({ provider: "xai", inputs: ["text"] });
    expect(cloudChatAcceptsInput(vision, "image")).toBe(true);
    expect(cloudChatAcceptsInput(plain, "image")).toBe(false);
    expect(cloudChatAcceptsInput(unknown, "image")).toBe(true);
    expect(cloudChatAcceptsInput(vision, "file")).toBe(false);
  });

  it("serialises attachments as content parts", () => {
    expect(toWireMessage({ role: "user", content: "hi" })).toEqual({ role: "user", content: "hi" });
    expect(
      toWireMessage({
        role: "user",
        content: "look",
        attachments: [
          { kind: "image", dataUrl: "data:image/png;base64,AAA" },
          { kind: "text", name: "a.txt", text: "body" },
          { kind: "file", name: "b.pdf", dataUrl: "data:application/pdf;base64,BBB" },
        ],
      }),
    ).toEqual({
      role: "user",
      content: [
        { type: "text", text: "look" },
        { type: "image_url", image_url: { url: "data:image/png;base64,AAA" } },
        { type: "text", text: "a.txt:\nbody" },
        { type: "file", file: { filename: "b.pdf", file_data: "data:application/pdf;base64,BBB" } },
      ],
    });
  });

  it("groups hero catalog models into Local device and unified Hanzo Cloud without mapping local to ollama", () => {
    const providers = cloudChatProviders(
      [
        { id: "enso", label: "Enso" },
        { id: "zen5", label: "Zen 5", provider: "hanzo" },
        { id: "claude-sonnet", label: "Claude Sonnet", provider: "anthropic" },
        { id: "gpt-5", label: "GPT 5", provider: "openai" },
        { id: "zen-local-7b", label: "Zen Local 7B", provider: "hanzo-local" },
      ],
      [{ id: "zen4-mini", engine: "Hanzo Engine" }],
      { unifiedCloud: true, includeLocal: true },
    );
    expect(providers.map((p) => [p.driver, p.displayName])).toEqual([
      ["zoo", "Zoo Labs"],
      ["local", "Devices · Local Private AI"],
      ["hanzo", "Hanzo Cloud"],
    ]);
    expect(providers[0]?.models.map((m) => m.slug)).toEqual(["zen5"]);
    expect(providers[1]?.models.map((m) => m.name)).toEqual(["Zen Local 7B", "zen4-mini"]);
    expect(providers[2]?.models.map((m) => m.slug)).toEqual([
      "enso",
      "claude-sonnet",
      "gpt-5",
    ]);
    expect(
      cloudChatSelection(
        [{ id: "claude-sonnet", label: "Claude Sonnet", provider: "anthropic" }],
        "claude-sonnet",
        null,
        { unifiedCloud: true },
      ).instanceId,
    ).toBe("hanzo");
  });

  it("routes linked-device models, path-based Qwen4 local models, and cloud Qwen4 models cleanly", () => {
    const providers = cloudChatProviders(
      [
        { id: "enso-auto", label: "Enso", provider: "hanzo" },
        { id: "zen7", label: "Zen 7", provider: "zenlm" },
        {
          id: "/Users/a/.hanzo/models/Qwen4-35B-A3B-3bit-text",
          label: "Qwen4 35B A3B (Local)",
          provider: "local",
        },
        {
          id: "device:mac-1:lmstudio:zenlm/zen-nano-0.6b",
          label: "Zen Nano 0.6B",
          provider: "My Devices · Antje's MacBook",
        },
        { id: "qwen/qwen4-35b-a3b", label: "Qwen4 35B A3B", provider: "qwen" },
      ],
      [],
      { unifiedCloud: true, includeLocal: true },
    );
    expect(providers.map((p) => [p.driver, p.displayName])).toEqual([
      ["zoo", "Zoo Labs"],
      ["local", "Devices · Local Private AI (Qwen)"],
      ["hanzo", "Hanzo Cloud"],
    ]);
    expect(providers[1]?.models.map((m) => m.slug)).toEqual([
      "/Users/a/.hanzo/models/Qwen4-35B-A3B-3bit-text",
      "device:mac-1:lmstudio:zenlm/zen-nano-0.6b",
    ]);
    expect(cloudChatDriver({ id: "qwen/qwen4-35b-a3b", label: "Qwen4 35B A3B" })).toBe("qwen");
  });

  it("sends attachments in the request body, and only text to the thread store", async () => {
    const bodies: Array<{ url: string; body: any }> = [];
    const controller = createCloudChatController({
      getAuth: async () => ({ accessToken: "t" }),
      options: {
        fetch: async (url, init) => {
          bodies.push({ url: String(url), body: JSON.parse(String(init?.body)) });
          return new Response("data: [DONE]\n\n", { status: 200 });
        },
      },
    });
    await controller.send("look", [{ kind: "image", dataUrl: "data:image/png;base64,AAA" }]);
    await controller.send("again");
    const chats = bodies.filter((entry) => entry.url.endsWith("/v1/chat/completions"));
    // messages[0] is the system turn that says the chat has no tools.
    expect(chats[0]?.body.messages[0].role).toBe("system");
    expect(chats[0]?.body.messages[1].content).toEqual([
      { type: "text", text: "look" },
      { type: "image_url", image_url: { url: "data:image/png;base64,AAA" } },
    ]);
    // The image stays in the conversation's later requests.
    expect(chats[1]?.body.messages[1].content).toHaveLength(2);
    expect(chats[1]?.body.messages.at(-1)).toEqual({ role: "user", content: "again" });
    const recorded = bodies.find((entry) => entry.url.includes("/conversations"));
    expect(recorded?.body.messages[0]).toEqual({ role: "user", content: "look" });
  });
});
