import type { HarnessProfile } from "@hanzo/dev-contracts";
import { tokenizeCliArgs } from "@hanzo/dev-shared/cliArgs";

const HANZO_DEV_CODEX_LAUNCH_ARGS_ENV = "HANZO_DEV_CODEX_LAUNCH_ARGS";

export const resolveCodexLaunchArgs = (
  launchArgs?: string,
  environment: NodeJS.ProcessEnv = process.env,
) => environment[HANZO_DEV_CODEX_LAUNCH_ARGS_ENV]?.trim() || launchArgs?.trim() || "";

const codexLaunchArgv = (launchArgs?: string): ReadonlyArray<string> => tokenizeCliArgs(launchArgs);

export const isNativeHanzoRuntimeDriver = (driver?: string): boolean =>
  driver === "hanzo" || driver === "hanzoGen";

const normalizedBinaryBasename = (binaryPath?: string): string =>
  binaryPath?.trim().replace(/\\/g, "/").split("/").pop()?.toLowerCase() ?? "";

const isHanzoGenBinary = (binaryPath?: string): boolean => {
  const base = normalizedBinaryBasename(binaryPath);
  return base === "gen" || base === "gen.exe" || base === "hanzo-gen" || base === "hanzo-gen.exe";
};

const isHanzoCliBinary = (binaryPath?: string): boolean => {
  const base = normalizedBinaryBasename(binaryPath);
  return base === "hanzo" || base === "hanzo.exe";
};

const isLegacyHanzoServeBinary = (binaryPath?: string): boolean => {
  const base = normalizedBinaryBasename(binaryPath);
  return (
    base === "hanzod" ||
    base === "hanzod.exe" ||
    base === "dev" ||
    base === "dev.exe" ||
    base === "hanzo-dev" ||
    base === "hanzo-dev.exe"
  );
};

export const isHanzoDevBinary = (binaryPath?: string): boolean => {
  if (!binaryPath) return false;
  return (
    isHanzoGenBinary(binaryPath) ||
    isHanzoCliBinary(binaryPath) ||
    isLegacyHanzoServeBinary(binaryPath)
  );
};

const stripProfileArgs = (args: ReadonlyArray<string>): Array<string> => {
  const kept: Array<string> = [];
  for (let index = 0; index < args.length; index++) {
    const arg = args[index];
    if (arg === undefined) continue;
    if (arg === "--profile" || arg === "-p") {
      const next = args[index + 1];
      if (next !== undefined && !next.startsWith("-")) {
        index++;
      }
      continue;
    }
    if (arg.startsWith("--profile=") || arg.startsWith("-p=") || /^-p[^-]/u.test(arg)) {
      continue;
    }
    kept.push(arg);
  }
  return kept;
};

const appServerSubcommandArgs = (binaryPath?: string): ReadonlyArray<string> => {
  if (isHanzoGenBinary(binaryPath)) return ["app-server"];
  if (isHanzoCliBinary(binaryPath)) return ["gen", "app-server"];
  if (isLegacyHanzoServeBinary(binaryPath)) return ["serve"];
  return ["app-server"];
};

// Hanzo unsubscribes only when it unloads a thread; Codex's own unload delay would stack on that.
export const codexAppServerArgs = (
  launchArgs?: string,
  binaryPath?: string,
  options?: { readonly harnessProfile?: HarnessProfile },
) => {
  const extra = codexLaunchArgv(launchArgs);
  const filteredExtra = options?.harnessProfile === undefined ? extra : stripProfileArgs(extra);
  return [
    ...appServerSubcommandArgs(binaryPath),
    "-c",
    "thread_unload_delay_secs=0",
    ...(options?.harnessProfile === undefined ? [] : ["--profile", options.harnessProfile]),
    ...filteredExtra,
  ];
};

interface LaunchArgFilter {
  readonly switches: ReadonlySet<string>;
  readonly valueFlags: ReadonlySet<string>;
  readonly inlinePrefixes: ReadonlyArray<string>;
}

const SHARED_VALUE_FLAGS = ["--config", "-c", "--enable", "--disable"];
const SHARED_INLINE_PREFIXES = ["--config=", "-c=", "--enable=", "--disable="];

const MCP_LIST_FILTER: LaunchArgFilter = {
  switches: new Set(),
  valueFlags: new Set([...SHARED_VALUE_FLAGS, "--profile", "-p"]),
  inlinePrefixes: [...SHARED_INLINE_PREFIXES, "--profile=", "-p="],
};

const EXEC_FILTER: LaunchArgFilter = {
  switches: new Set(["--strict-config", "--oss"]),
  valueFlags: new Set([...SHARED_VALUE_FLAGS, "--local-provider", "--profile", "-p"]),
  inlinePrefixes: [...SHARED_INLINE_PREFIXES, "--local-provider=", "--profile=", "-p="],
};

const filterLaunchArgs = (launchArgs: string | undefined, allowed: LaunchArgFilter) => {
  const args = codexLaunchArgv(launchArgs);
  const kept: Array<string> = [];

  for (let index = 0; index < args.length; index++) {
    const rawArg = args[index];
    if (rawArg === undefined) continue;
    const arg = rawArg.replace(/^(-[cp])(?=[^=])/u, "$1=");

    if (allowed.switches.has(arg)) {
      kept.push(arg);
    } else if (allowed.valueFlags.has(arg)) {
      const value = args[index + 1];
      if (value !== undefined && !value.startsWith("-")) {
        kept.push(arg, value);
        index++;
      }
    } else if (allowed.inlinePrefixes.some((prefix) => arg.startsWith(prefix))) {
      kept.push(arg);
    }
  }

  return kept;
};

const HOOK_FEATURES = new Set(["hooks", "codex_hooks"]);

// Feature toggles beat config overrides, so a launch arg's hook enable would undo ours.
export const codexExecLaunchArgs = (launchArgs?: string) => {
  const args = filterLaunchArgs(launchArgs, EXEC_FILTER);
  return args.filter((arg, index) => {
    if (arg.startsWith("--enable=")) return !HOOK_FEATURES.has(arg.slice("--enable=".length));
    if (arg === "--enable") return !HOOK_FEATURES.has(args[index + 1] ?? "");
    return !(args[index - 1] === "--enable" && HOOK_FEATURES.has(arg));
  });
};

export const codexMcpListLaunchArgs = (launchArgs?: string) =>
  filterLaunchArgs(launchArgs, MCP_LIST_FILTER);
