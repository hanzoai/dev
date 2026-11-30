import { describe, expect, it } from "vite-plus/test";

import {
  NO_TOOLS_NOTE,
  createCloudChatController,
  settleReply,
  shownWhileStreaming,
  splitToolText,
} from "./index.ts";

const auth = { accessToken: "tok", orgId: "acme" };
const chunk = (text: string) =>
  `data: ${JSON.stringify({ choices: [{ delta: { content: text } }] })}\n\n`;

/** The reply in hanzo-inc/cloud issue 1140: Enso Ultra answered "status" with this, as text. */
const FS_CALL = '{"tool":"fs","args":{"action":"list","path":"."}}';

describe("splitToolText", () => {
  it("recognises a reply that is only a tool call written as text", () => {
    expect(splitToolText(FS_CALL)).toEqual({
      text: "",
      calls: [{ name: "fs", args: { action: "list", path: "." } }],
    });
  });

  it("takes a call off the end of prose, bare or fenced", () => {
    const said = "Let me first check your workspace for any existing plans or files.";
    expect(splitToolText(`${said}\n\n${FS_CALL}`).text).toBe(said);
    expect(splitToolText(`${said}\n\`\`\`json\n${FS_CALL}\n\`\`\``).text).toBe(said);
  });

  it("reads the other shapes models write calls in", () => {
    expect(
      splitToolText('{"name":"read_file","arguments":{"path":"plan.md"}}').calls[0]?.name,
    ).toBe("read_file");
    expect(
      splitToolText(
        '{"type":"function","function":{"name":"search","arguments":"{\\"q\\":\\"x\\"}"}}',
      ).calls[0]?.name,
    ).toBe("search");
    expect(
      splitToolText('[{"tool":"fs","args":{}},{"tool":"shell","args":{"cmd":"ls"}}]').calls,
    ).toHaveLength(2);
    expect(splitToolText('<tool_call>{"name":"fs","arguments":{}}</tool_call>')).toEqual({
      text: "",
      calls: [{ name: "fs", args: null }],
    });
    expect(
      splitToolText("Now let me run it.\n<｜DSML｜tool_calls>exec_command ls</｜DSML｜tool_calls>")
        .text,
    ).toBe("Now let me run it.");
  });

  it("leaves JSON the person asked for, and a call shown as an example inside an answer", () => {
    const data = '{"name":"Ada","args":{"x":1},"age":36}';
    expect(splitToolText(data)).toEqual({ text: data, calls: [] });
    expect(splitToolText('{"name":"Ada","age":36}').calls).toEqual([]);
    const example = `A tool call looks like this:\n\n${FS_CALL}\n\nThe model sends it; the client runs it.`;
    expect(splitToolText(example)).toEqual({ text: example, calls: [] });
    const code = "```ts\nconst x = { tool: 1 };\n```";
    expect(splitToolText(code)).toEqual({ text: code, calls: [] });
  });
});

describe("shownWhileStreaming", () => {
  it("never draws a call while it is written", () => {
    for (let i = 1; i <= FS_CALL.length; i++)
      expect(shownWhileStreaming(FS_CALL.slice(0, i))).toBe("");
    const said = "Let me check.\n";
    for (let i = 1; i <= FS_CALL.length; i++)
      expect(shownWhileStreaming(said + FS_CALL.slice(0, i))).toBe("Let me check.");
    expect(shownWhileStreaming('Checking.\n```json\n{"to')).toBe("Checking.");
    expect(shownWhileStreaming("Checking.\n<tool_ca")).toBe("Checking.");
  });

  it("shows ordinary JSON and code as they stream", () => {
    expect(shownWhileStreaming('Here:\n{"city":"Austin","neigh')).toBe(
      'Here:\n{"city":"Austin","neigh',
    );
    expect(shownWhileStreaming("```python\nprint(1)")).toBe("```python\nprint(1)");
    expect(shownWhileStreaming("Plain words")).toBe("Plain words");
  });
});

describe("settleReply", () => {
  it("says which tool was asked for when the reply was nothing else", () => {
    const settled = settleReply(FS_CALL);
    expect(settled).not.toContain("{");
    expect(settled).toContain("(fs)");
  });

  it("keeps a reply with no call exactly as it came", () => {
    expect(settleReply("  Hello.\n")).toBe("  Hello.\n");
  });
});

describe("the chat with a model that writes tool calls as text", () => {
  it("tells the model it has no tools, never shows the call, and keeps a plain answer", async () => {
    const bodies: Array<{ messages: Array<{ role: string; content: unknown }> }> = [];
    const recorded: Array<{ messages: Array<{ role: string; content: string }> }> = [];
    const chat = createCloudChatController({
      getAuth: async () => auth,
      options: {
        baseUrl: "https://api.test",
        fetch: (async (url: string, init?: RequestInit) => {
          if (url.endsWith("/v1/chat/completions")) {
            bodies.push(JSON.parse(String(init?.body)));
            const parts = [FS_CALL.slice(0, 9), FS_CALL.slice(9, 30), FS_CALL.slice(30)];
            return new Response(parts.map(chunk).join("") + "data: [DONE]\n\n", { status: 200 });
          }
          if (url.endsWith("/conversations")) {
            recorded.push(JSON.parse(String(init?.body)));
            return new Response(JSON.stringify({ conversationId: "c1" }), { status: 200 });
          }
          return new Response("{}", { status: 404 });
        }) as never,
      },
    });
    const seen: string[] = [];
    chat.subscribe(() => {
      const last = chat.getState().messages.at(-1);
      if (last?.role === "assistant") seen.push(last.content);
    });
    await chat.send("status");
    expect(bodies[0]?.messages[0]).toEqual({ role: "system", content: NO_TOOLS_NOTE });
    for (const shown of seen) expect(shown).not.toContain('"tool"');
    const answer = chat.getState().messages.at(-1);
    expect(answer?.role).toBe("assistant");
    expect(answer?.content).toContain("(fs)");
    expect(answer?.content).not.toContain("{");
    expect(JSON.stringify(recorded)).not.toContain('\\"tool\\"');
  });
});
