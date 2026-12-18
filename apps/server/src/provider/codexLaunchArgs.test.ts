import * as NodeAssert from "node:assert/strict";

import { describe, it } from "vite-plus/test";

import {
  codexAppServerArgs,
  codexExecLaunchArgs,
  codexMcpListLaunchArgs,
  isHanzoDevBinary,
  isNativeHanzoRuntimeDriver,
} from "./codexLaunchArgs.ts";

describe("codexAppServerArgs", () => {
  it.each([
    {
      name: "preserves escaped TOML quotes in config values",
      launchArgs: String.raw`--config model=\"gpt-6.1-sol\" --strict-config`,
      expected: ["--config", 'model="gpt-6.1-sol"', "--strict-config"],
    },
    {
      name: "lets launch args override the unload delay",
      launchArgs: "-c thread_unload_delay_secs=1800",
      expected: ["-c", "thread_unload_delay_secs=1800"],
    },
  ])("asks Codex to unload unsubscribed threads immediately and $name", (row) => {
    NodeAssert.deepStrictEqual(codexAppServerArgs(row.launchArgs), [
      "app-server",
      "-c",
      "thread_unload_delay_secs=0",
      ...row.expected,
    ]);
  });
});

describe("codexExecLaunchArgs", () => {
  it("keeps shared codex flags and omits app-server-only flags", () => {
    NodeAssert.deepStrictEqual(
      codexExecLaunchArgs('--strict-config --enable foo --listen off --config model="gpt 5"'),
      ["--strict-config", "--enable", "foo", "--config", "model=gpt 5"],
    );
  });

  it("drops launch args that enable user hooks", () => {
    NodeAssert.deepStrictEqual(
      codexExecLaunchArgs(
        "--enable hooks --enable=hooks --enable codex_hooks --enable=codex_hooks --enable foo --disable hooks",
      ),
      ["--enable", "foo", "--disable", "hooks"],
    );
  });

  it("does not pair value-taking flags with adjacent flags", () => {
    NodeAssert.deepStrictEqual(codexExecLaunchArgs("--config --strict-config --enable --disable"), [
      "--strict-config",
    ]);
  });
});

describe.each(["", "="])("codex exec and mcp list launch args with -p%swork", (separator) => {
  const launchArgs = `--strict-config --oss --local-provider ollama --profile local -p${separator}work -c${separator}model_provider=ollama --listen off --enable foo`;

  it("keeps the local model provider flags for codex exec", () => {
    NodeAssert.deepStrictEqual(codexExecLaunchArgs(launchArgs), [
      "--strict-config",
      "--oss",
      "--local-provider",
      "ollama",
      "--profile",
      "local",
      "-p=work",
      "-c=model_provider=ollama",
      "--enable",
      "foo",
    ]);
  });

  it("keeps the selected profile and drops exec-only flags for codex mcp list", () => {
    NodeAssert.deepStrictEqual(codexMcpListLaunchArgs(launchArgs), [
      "--profile",
      "local",
      "-p=work",
      "-c=model_provider=ollama",
      "--enable",
      "foo",
    ]);
  });
});

describe("harness profile launch arguments", () => {
  it("recognizes native Hanzo drivers and hanzo-gen / hanzod binaries", () => {
    NodeAssert.strictEqual(isNativeHanzoRuntimeDriver("hanzo"), true);
    NodeAssert.strictEqual(isNativeHanzoRuntimeDriver("hanzoGen"), true);
    NodeAssert.strictEqual(isNativeHanzoRuntimeDriver("codex"), false);
    NodeAssert.strictEqual(isNativeHanzoRuntimeDriver("acpRegistry"), false);

    NodeAssert.strictEqual(isHanzoDevBinary("/usr/local/bin/hanzo-gen"), true);
    NodeAssert.strictEqual(isHanzoDevBinary("/usr/local/bin/hanzod"), true);
    NodeAssert.strictEqual(isHanzoDevBinary("/usr/local/bin/gen"), true);
    NodeAssert.strictEqual(isHanzoDevBinary("/usr/local/bin/codex"), false);
  });

  it("uses native app-server for gen/hanzo-gen, gen app-server for hanzo CLI, and serve for hanzod", () => {
    NodeAssert.deepStrictEqual(
      codexAppServerArgs("--profile old -p legacy -c foo=bar", "/usr/local/bin/hanzo-gen", {
        harnessProfile: "minimal",
      }),
      ["app-server", "-c", "thread_unload_delay_secs=0", "--profile", "minimal", "-c", "foo=bar"],
    );
    NodeAssert.deepStrictEqual(
      codexAppServerArgs("", "/usr/local/bin/gen", { harnessProfile: "adaptive" }),
      ["app-server", "-c", "thread_unload_delay_secs=0", "--profile", "adaptive"],
    );
    NodeAssert.deepStrictEqual(
      codexAppServerArgs("", "/usr/local/bin/hanzo", { harnessProfile: "structured" }),
      ["gen", "app-server", "-c", "thread_unload_delay_secs=0", "--profile", "structured"],
    );
    NodeAssert.deepStrictEqual(codexAppServerArgs("", "hanzo.exe"), [
      "gen",
      "app-server",
      "-c",
      "thread_unload_delay_secs=0",
    ]);
    NodeAssert.deepStrictEqual(
      codexAppServerArgs("", "/usr/local/bin/hanzod", { harnessProfile: "structured" }),
      ["serve", "-c", "thread_unload_delay_secs=0", "--profile", "structured"],
    );
  });
});
