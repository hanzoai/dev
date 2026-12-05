import { useAtomValue } from "@effect/atom-react";
import type {
  FreehandCloudResultsReport,
  FreehandEvalReceipt,
  FreehandProfileMode,
  FreehandProfileResult,
} from "@hanzo/dev-contracts";
import * as AsyncResult from "effect/reactivity/AsyncResult";
import * as Cause from "effect/Cause";
import { T, useGT, Var } from "gt-react";
import {
  CheckCircle2Icon,
  CloudUploadIcon,
  FlaskConicalIcon,
  GlobeIcon,
  PlayIcon,
  RefreshCwIcon,
  ShieldCheckIcon,
  TerminalIcon,
  XCircleIcon,
} from "lucide-react";
import { useEffect, useState } from "react";

import { appAtomRegistry } from "../../rpc/atomRegistry";
import {
  freehandCloudResultsAtomFamily,
  freehandSuitesAtomFamily,
  runFreehandEvalCommand,
} from "../../state/freehand";
import { primaryEnvironmentIdAtom } from "../../state/primaryEnvironment";
import { useAtomCommand } from "../../state/use-atom-command";
import { AppRouteModal, AppRouteModalClose } from "../AppRouteModal";
import { Badge } from "../ui/badge";
import { Button } from "../ui/button";
import { Input } from "../ui/input";
import { ScrollArea } from "../ui/scroll-area";
import { WorkspacePageContainer } from "../WorkspacePageContainer";

const MODEL_PRESETS = ["enso", "zen4", "zen4-coder", "zen5"] as const;

function formatDuration(ms: number): string {
  if (ms < 1000) return `${ms}ms`;
  return `${(ms / 1000).toFixed(1)}s`;
}

function formatNumber(n: number): string {
  return n.toLocaleString();
}

function formatPct(n: number | null | undefined): string {
  if (n === null || n === undefined) return "-";
  return `${n.toFixed(1)}%`;
}

function extractFailure(result: AsyncResult.AsyncResult<unknown, unknown>): string | null {
  if (!AsyncResult.isFailure(result)) return null;
  const err = Cause.squash(result.cause);
  if (err && typeof err === "object" && "message" in err && typeof err.message === "string") {
    return err.message;
  }
  return String(err);
}

export function FreehandEvalsPage() {
  const gt = useGT();
  const environmentId = useAtomValue(primaryEnvironmentIdAtom);
  const [suite, setSuite] = useState<string>("core");
  const [customSuitePath, setCustomSuitePath] = useState<string>("");
  const [profile, setProfile] = useState<FreehandProfileMode>("both");
  const [model, setModel] = useState<string>("enso");
  const [mockMode, setMockMode] = useState<boolean>(false);
  const [shareToCloud, setShareToCloud] = useState<boolean>(true);
  const [filterSuite, setFilterSuite] = useState<string>("");
  const [filterModel, setFilterModel] = useState<string>("");
  const [latestReceipt, setLatestReceipt] = useState<FreehandEvalReceipt | null>(null);
  const [runError, setRunError] = useState<string | null>(null);
  const [running, setRunning] = useState<boolean>(false);
  const [elapsedSec, setElapsedSec] = useState<number>(0);

  const profileOptions: ReadonlyArray<{
    readonly value: FreehandProfileMode;
    readonly label: string;
    readonly hint: string;
  }> = [
    {
      value: "minimal",
      label: gt("Minimal (1 shell)"),
      hint: gt("Verified Gen Minimal single-shell harness"),
    },
    {
      value: "both",
      label: gt("Paired A/B"),
      hint: gt("Matched Minimal vs Structured on identical workspaces"),
    },
    {
      value: "structured",
      label: gt("Structured (9 tools)"),
      hint: gt("Reference multi-tool harness baseline"),
    },
  ];

  const runEval = useAtomCommand(runFreehandEvalCommand);

  const suitesResult = useAtomValue(
    environmentId !== null
      ? freehandSuitesAtomFamily({ environmentId, input: {} })
      : freehandSuitesAtomFamily({ environmentId: "local" as never, input: {} }),
  );
  const cloudInput = {
    limit: 50,
    ...(filterSuite.trim() ? { suite: filterSuite.trim() } : {}),
    ...(filterModel.trim() ? { model: filterModel.trim() } : {}),
  };
  const cloudResult = useAtomValue(
    environmentId !== null
      ? freehandCloudResultsAtomFamily({ environmentId, input: cloudInput })
      : freehandCloudResultsAtomFamily({ environmentId: "local" as never, input: cloudInput }),
  );

  // oxlint-disable-next-line hanzo/no-unreasoned-state-sync -- drives a live 1s interval timer while an evaluation run is active
  useEffect(() => {
    if (!running) {
      return;
    }
    const id = setInterval(() => setElapsedSec((s) => s + 1), 1000);
    return () => clearInterval(id);
  }, [running]);

  const suites = AsyncResult.isSuccess(suitesResult) ? suitesResult.value.suites : [];
  const cloudReport: FreehandCloudResultsReport | null = AsyncResult.isSuccess(cloudResult)
    ? cloudResult.value
    : null;
  const cloudError = extractFailure(cloudResult);

  const handleRefreshCloud = () => {
    if (!environmentId) return;
    appAtomRegistry.refresh(freehandCloudResultsAtomFamily({ environmentId, input: cloudInput }));
  };

  const handleRun = async () => {
    if (!environmentId || running) return;
    setElapsedSec(0);
    setRunning(true);
    setRunError(null);
    try {
      const effectiveSuite =
        suite === "__custom__" ? customSuitePath.trim() || "core" : suite;
      const result = await runEval({
        environmentId,
        input: {
          suite: effectiveSuite,
          profile,
          ...(model.trim() ? { model: model.trim() } : {}),
          mock: mockMode,
          share: shareToCloud,
        },
      });
      if (AsyncResult.isSuccess(result)) {
        setLatestReceipt(result.value);
        appAtomRegistry.refresh(freehandCloudResultsAtomFamily({ environmentId, input: cloudInput }));
      } else {
        setRunError(extractFailure(result) ?? gt("Freehand evaluation failed"));
      }
    } catch (err) {
      setRunError(err instanceof Error ? err.message : String(err));
    } finally {
      setRunning(false);
    }
  };

  return (
    <AppRouteModal label={gt("Freehand Evals")}>
      <div className="flex h-full min-h-0 flex-col bg-background text-foreground">
        <header className="flex shrink-0 flex-wrap items-center justify-between gap-3 border-b border-border/70 px-4 py-3 sm:px-6">
          <div className="flex min-w-0 items-center gap-2.5">
            <div className="flex size-8 shrink-0 items-center justify-center rounded-lg bg-foreground/8 text-foreground">
              <FlaskConicalIcon className="size-4" />
            </div>
            <div className="min-w-0">
              <div className="flex items-center gap-2">
                <h1 className="truncate text-sm font-semibold tracking-tight sm:text-base">
                  <T>Freehand Evals</T>
                </h1>
                <Badge size="sm" variant="outline">
                  <T>Gen Minimal</T>
                </Badge>
              </div>
              <p className="truncate text-xs text-muted-foreground">
                <T>Single-shell matched evaluations and distributed Hanzo Cloud results</T>
              </p>
            </div>
          </div>
          <div className="flex items-center gap-2">
            <Button
              size="sm"
              variant="outline"
              onClick={handleRefreshCloud}
              disabled={!environmentId}
            >
              <RefreshCwIcon className="size-3.5" />
              <T>Refresh Fleet</T>
            </Button>
            <AppRouteModalClose />
          </div>
        </header>

        <ScrollArea className="min-h-0 flex-1">
          <WorkspacePageContainer className="space-y-6 py-5 sm:py-6">
            {/* Run Configuration */}
            <section className="rounded-xl border border-border/70 bg-card/50 p-4 sm:p-5">
              <div className="mb-4 flex flex-wrap items-center justify-between gap-2">
                <div>
                  <h2 className="text-sm font-semibold">
                    <T>Run Evaluation</T>
                  </h2>
                  <p className="text-xs text-muted-foreground">
                    <T>
                      Executes directly via native <code className="font-mono">hanzo-gen</code> in
                      isolated sandboxed workspaces
                    </T>
                  </p>
                </div>
                <Badge size="sm" variant={mockMode ? "outline" : "default"}>
                  {mockMode ? (
                    <T>Offline Deterministic Mock</T>
                  ) : (
                    <T>Live Hanzo Cloud Model</T>
                  )}
                </Badge>
              </div>

              <div className="grid grid-cols-1 gap-4 md:grid-cols-2 lg:grid-cols-4">
                {/* Suite */}
                <div className="space-y-1.5">
                  <label className="text-xs font-medium text-muted-foreground" htmlFor="fh-suite">
                    <T>Task Suite</T>
                  </label>
                  <select
                    id="fh-suite"
                    value={suite}
                    onChange={(e) => setSuite(e.target.value)}
                    className="h-9 w-full rounded-lg border border-border bg-background px-2.5 text-xs text-foreground outline-none focus:ring-2 focus:ring-inset focus:ring-ring"
                  >
                    {suites.length > 0 ? (
                      suites.map((s) => (
                        <option key={s.id} value={s.id}>
                          {gt("{title} ({count} tasks)", { title: s.title, count: s.taskCount })}
                        </option>
                      ))
                    ) : (
                      <>
                        <option value="core">{gt("Freehand Core (6 tasks)")}</option>
                        <option value="quick">{gt("Freehand Quick (2 tasks)")}</option>
                      </>
                    )}
                    <option value="__custom__">{gt("Custom JSON / JSONL suite...")}</option>
                  </select>
                  {suite === "__custom__" ? (
                    <Input
                      value={customSuitePath}
                      onChange={(e) => setCustomSuitePath(e.target.value)}
                      placeholder="/path/to/suite.jsonl"
                      className="mt-1.5 h-8"
                    />
                  ) : null}
                </div>

                {/* Profile */}
                <div className="space-y-1.5">
                  <label
                    className="text-xs font-medium text-muted-foreground"
                    htmlFor="fh-profile"
                  >
                    <T>Harness Profile</T>
                  </label>
                  <select
                    id="fh-profile"
                    value={profile}
                    onChange={(e) => setProfile(e.target.value as FreehandProfileMode)}
                    className="h-9 w-full rounded-lg border border-border bg-background px-2.5 text-xs text-foreground outline-none focus:ring-2 focus:ring-inset focus:ring-ring"
                  >
                    {profileOptions.map((opt) => (
                      <option key={opt.value} value={opt.value}>
                        {opt.label}
                      </option>
                    ))}
                  </select>
                  <p className="text-2xs text-muted-foreground">
                    {profileOptions.find((o) => o.value === profile)?.hint}
                  </p>
                </div>

                {/* Model */}
                <div className="space-y-1.5">
                  <label className="text-xs font-medium text-muted-foreground" htmlFor="fh-model">
                    <T>Model ID</T>
                  </label>
                  <Input
                    id="fh-model"
                    value={model}
                    onChange={(e) => setModel(e.target.value)}
                    disabled={mockMode}
                    placeholder="enso"
                    className="h-9"
                  />
                  <div className="flex flex-wrap gap-1 pt-0.5">
                    {MODEL_PRESETS.map((preset) => (
                      <button
                        key={preset}
                        type="button"
                        disabled={mockMode}
                        onClick={() => setModel(preset)}
                        className="rounded border border-border/70 px-1.5 py-0.5 text-3xs text-muted-foreground transition hover:border-foreground/40 hover:text-foreground disabled:opacity-40"
                      >
                        {preset.split("/").at(-1)}
                      </button>
                    ))}
                  </div>
                </div>

                {/* Execution & Sharing Controls */}
                <div className="flex flex-col justify-between gap-2.5 rounded-lg border border-border/60 bg-background/60 p-3">
                  <label className="flex cursor-pointer items-start gap-2 text-xs">
                    <input
                      type="checkbox"
                      checked={shareToCloud}
                      onChange={(e) => setShareToCloud(e.target.checked)}
                      className="mt-0.5 size-3.5 accent-foreground"
                    />
                    <span className="leading-tight">
                      <span className="font-medium text-foreground">
                        <T>Share to Hanzo Cloud</T>
                      </span>
                      <span className="block text-2xs text-muted-foreground">
                        <T>Anonymous metrics only, no files or secrets</T>
                      </span>
                    </span>
                  </label>
                  <label className="flex cursor-pointer items-center gap-2 text-xs">
                    <input
                      type="checkbox"
                      checked={mockMode}
                      onChange={(e) => setMockMode(e.target.checked)}
                      className="size-3.5 accent-foreground"
                    />
                    <span className="text-muted-foreground">
                      <T>Deterministic mock (offline CI)</T>
                    </span>
                  </label>
                </div>
              </div>

              <div className="mt-4 flex flex-wrap items-center justify-between gap-3 border-t border-border/50 pt-3.5">
                <div className="flex items-center gap-2 text-xs text-muted-foreground">
                  <TerminalIcon className="size-3.5 shrink-0" />
                  <code className="truncate font-mono text-2xs">
                    {`hanzo freehand run --suite ${
                      suite === "__custom__" ? customSuitePath || "<path>" : suite
                    } --profile ${profile}${
                      mockMode ? " --mock" : ` --model ${model || "default"}`
                    }${shareToCloud ? " --share" : ""}`}
                  </code>
                </div>
                <Button
                  size="sm"
                  onClick={() => void handleRun()}
                  disabled={running || !environmentId}
                >
                  <PlayIcon className="size-3.5" />
                  {running ? (
                    <T>
                      Running (<Var>{elapsedSec}</Var>s)...
                    </T>
                  ) : (
                    <T>Run Freehand Eval</T>
                  )}
                </Button>
              </div>

              {runError ? (
                <div className="mt-3 rounded-lg border border-destructive/40 bg-destructive/10 px-3 py-2 text-xs text-destructive">
                  {runError}
                </div>
              ) : null}
            </section>

            {/* Latest Run Receipt */}
            {latestReceipt ? (
              <section className="space-y-4 rounded-xl border border-border/70 bg-card/50 p-4 sm:p-5">
                <div className="flex flex-wrap items-center justify-between gap-2">
                  <div>
                    <div className="flex flex-wrap items-center gap-2">
                      <h2 className="text-sm font-semibold">
                        <T>Run Receipt</T>
                      </h2>
                      <code className="rounded bg-muted px-1.5 py-0.5 font-mono text-2xs">
                        {latestReceipt.runId}
                      </code>
                      <Badge size="sm" variant="outline">
                        {latestReceipt.modelId}
                      </Badge>
                    </div>
                    <p className="mt-0.5 text-xs text-muted-foreground">
                      <T>
                        Suite: <Var>{latestReceipt.suite}</Var> · <Var>{latestReceipt.os}</Var>/
                        <Var>{latestReceipt.arch}</Var> · node{" "}
                        <Var>{latestReceipt.nodeFingerprint}</Var>
                      </T>
                    </p>
                  </div>
                  {latestReceipt.cloud ? (
                    latestReceipt.cloud.shared ? (
                      <Badge size="sm" variant="default">
                        <CloudUploadIcon className="size-3" />
                        <T>
                          Shared to <Var>{latestReceipt.cloud.dataset}</Var>
                        </T>
                      </Badge>
                    ) : (
                      <Badge size="sm" variant="destructive">
                        <T>
                          Cloud share failed: <Var>{latestReceipt.cloud.error ?? "unknown"}</Var>
                        </T>
                      </Badge>
                    )
                  ) : null}
                </div>

                <div
                  className={
                    latestReceipt.profiles.length > 1
                      ? "grid grid-cols-1 gap-4 lg:grid-cols-2"
                      : "grid grid-cols-1 gap-4"
                  }
                >
                  {latestReceipt.profiles.map((prof) => (
                    <ProfileReceiptCard key={prof.profile} profile={prof} />
                  ))}
                </div>
              </section>
            ) : null}

            {/* Distributed Fleet Results */}
            <section className="space-y-4 rounded-xl border border-border/70 bg-card/50 p-4 sm:p-5">
              <div className="flex flex-wrap items-center justify-between gap-3">
                <div className="flex items-center gap-2">
                  <GlobeIcon className="size-4 text-muted-foreground" />
                  <div>
                    <h2 className="text-sm font-semibold">
                      <T>Distributed Cloud Fleet</T>
                    </h2>
                    <p className="text-xs text-muted-foreground">
                      <T>
                        Aggregated CLI and Desktop runs in{" "}
                        <code className="font-mono">
                          /v1/eval/datasets/<Var>{cloudReport?.dataset ?? "freehand-results"}</Var>
                        </code>
                      </T>
                    </p>
                  </div>
                </div>
                <div className="flex flex-wrap items-center gap-2">
                  <Input
                    value={filterSuite}
                    onChange={(e) => setFilterSuite(e.target.value)}
                    placeholder={gt("Filter suite...")}
                    className="h-8 w-28"
                  />
                  <Input
                    value={filterModel}
                    onChange={(e) => setFilterModel(e.target.value)}
                    placeholder={gt("Filter model...")}
                    className="h-8 w-40"
                  />
                </div>
              </div>

              <div className="grid grid-cols-2 gap-3 lg:grid-cols-4">
                <KpiCard
                  label={gt("Collected Runs")}
                  value={cloudReport ? formatNumber(cloudReport.totalRuns) : "-"}
                  sub={
                    cloudReport
                      ? gt("{live} live · {nodes} nodes", {
                          live: cloudReport.liveRuns,
                          nodes: cloudReport.uniqueNodes,
                        })
                      : gt("Loading...")
                  }
                />
                <KpiCard
                  label={gt("Minimal Avg Pass")}
                  value={formatPct(cloudReport?.avgMinimalPassRate)}
                  sub={gt("Verified single-shell")}
                />
                <KpiCard
                  label={gt("Structured Avg Pass")}
                  value={formatPct(cloudReport?.avgStructuredPassRate)}
                  sub={gt("9-tool reference")}
                />
                <KpiCard
                  label={gt("Schema Reduction")}
                  value={
                    cloudReport?.avgSchemaReductionPct !== null &&
                    cloudReport?.avgSchemaReductionPct !== undefined
                      ? `-${cloudReport.avgSchemaReductionPct.toFixed(1)}%`
                      : "-"
                  }
                  sub={
                    cloudReport
                      ? gt("{count} unique models", { count: cloudReport.uniqueModels })
                      : gt("Tool schema bytes")
                  }
                />
              </div>

              {cloudError ? (
                <div className="rounded-lg border border-border/70 bg-muted/40 px-3 py-2 text-xs text-muted-foreground">
                  <T>
                    Cloud fleet unavailable: <Var>{cloudError}</Var>
                  </T>
                </div>
              ) : null}

              <div className="overflow-x-auto rounded-lg border border-border/60">
                <table className="w-full min-w-160 border-collapse text-left text-xs">
                  <thead>
                    <tr className="border-b border-border/60 bg-muted/30 text-2xs text-muted-foreground">
                      <th className="px-3 py-2 font-medium">
                        <T>Run ID</T>
                      </th>
                      <th className="px-3 py-2 font-medium">
                        <T>Source</T>
                      </th>
                      <th className="px-3 py-2 font-medium">
                        <T>Suite</T>
                      </th>
                      <th className="px-3 py-2 font-medium">
                        <T>Model</T>
                      </th>
                      <th className="px-3 py-2 font-medium text-right">
                        <T>Minimal</T>
                      </th>
                      <th className="px-3 py-2 font-medium text-right">
                        <T>Structured</T>
                      </th>
                      <th className="px-3 py-2 font-medium text-right">
                        <T>Tokens</T>
                      </th>
                      <th className="px-3 py-2 font-medium text-right">
                        <T>Duration</T>
                      </th>
                      <th className="px-3 py-2 font-medium">
                        <T>Node</T>
                      </th>
                    </tr>
                  </thead>
                  <tbody className="divide-y divide-border/50">
                    {cloudReport && cloudReport.entries.length > 0 ? (
                      cloudReport.entries.map((entry) => (
                        <tr key={entry.runId} className="hover:bg-muted/20">
                          <td className="px-3 py-2 font-mono text-2xs">
                            <div className="flex items-center gap-1.5">
                              {entry.verifiedMinimal ? (
                                <ShieldCheckIcon className="size-3.5 shrink-0 text-success" />
                              ) : null}
                              <span className="truncate">{entry.runId}</span>
                            </div>
                          </td>
                          <td className="px-3 py-2">
                            <Badge size="sm" variant="outline">
                              {entry.source}
                            </Badge>
                          </td>
                          <td className="px-3 py-2">{entry.suite}</td>
                          <td className="px-3 py-2 font-mono text-2xs">{entry.modelId}</td>
                          <td className="px-3 py-2 text-right font-medium">
                            {formatPct(entry.minimalPassRate)}
                          </td>
                          <td className="px-3 py-2 text-right text-muted-foreground">
                            {formatPct(entry.structuredPassRate)}
                          </td>
                          <td className="px-3 py-2 text-right text-muted-foreground">
                            {formatNumber(entry.totalTokens)}
                          </td>
                          <td className="px-3 py-2 text-right text-muted-foreground">
                            {formatDuration(entry.durationMs)}
                          </td>
                          <td className="px-3 py-2 font-mono text-2xs text-muted-foreground">
                            {entry.nodeFingerprint || "-"}
                          </td>
                        </tr>
                      ))
                    ) : (
                      <tr>
                        <td
                          colSpan={9}
                          className="px-3 py-6 text-center text-xs text-muted-foreground"
                        >
                          {AsyncResult.isInitial(cloudResult) ? (
                            <T>Loading distributed Freehand results from Hanzo Cloud...</T>
                          ) : (
                            <T>
                              No shared runs yet. Run an eval with Share to Hanzo Cloud enabled to
                              populate the fleet.
                            </T>
                          )}
                        </td>
                      </tr>
                    )}
                  </tbody>
                </table>
              </div>
            </section>
          </WorkspacePageContainer>
        </ScrollArea>
      </div>
    </AppRouteModal>
  );
}

function KpiCard({
  label,
  value,
  sub,
}: {
  readonly label: string;
  readonly value: string;
  readonly sub: string;
}) {
  return (
    <div className="rounded-lg border border-border/60 bg-background/60 p-3">
      <div className="text-2xs text-muted-foreground">{label}</div>
      <div className="mt-1 text-lg font-semibold tracking-tight">{value}</div>
      <div className="mt-0.5 truncate text-2xs text-muted-foreground">{sub}</div>
    </div>
  );
}

function ProfileReceiptCard({ profile }: { readonly profile: FreehandProfileResult }) {
  return (
    <div className="space-y-3 rounded-lg border border-border/70 bg-background/70 p-3.5">
      <div className="flex flex-wrap items-center justify-between gap-2">
        <div className="flex items-center gap-2">
          <span className="text-xs font-semibold uppercase tracking-wide">{profile.profile}</span>
          {profile.verifiedMinimal ? (
            <Badge size="sm" variant="default">
              <ShieldCheckIcon className="size-3" />
              <T>verified-minimal</T>
            </Badge>
          ) : (
            <Badge size="sm" variant="outline">
              {profile.verificationStatus}
            </Badge>
          )}
        </div>
        <span className="text-sm font-semibold">
          {profile.passed}/{profile.total} ({profile.passRate.toFixed(1)}%)
        </span>
      </div>

      <div className="grid grid-cols-2 gap-2 text-2xs text-muted-foreground sm:grid-cols-4">
        <div>
          <span className="block text-foreground font-medium">
            {profile.effectiveToolCount === 1 ? (
              <T>1 tool</T>
            ) : (
              <T>
                <Var>{profile.effectiveToolCount}</Var> tools
              </T>
            )}
          </span>
          {`${profile.toolSchemaBytes}B${
            profile.schemaByteReductionPct > 0
              ? ` (-${profile.schemaByteReductionPct.toFixed(1)}%)`
              : ""
          }`}
        </div>
        <div>
          <span className="block text-foreground font-medium">
            {formatNumber(profile.totalInputTokens + profile.totalOutputTokens)}
          </span>
          <T>tokens</T>
        </div>
        <div>
          <span className="block text-foreground font-medium">
            {formatDuration(profile.durationMs)}
          </span>
          <T>wall time</T>
        </div>
        <div>
          <span className="block text-foreground font-medium">
            <T>
              <Var>{profile.policyViolationsBlocked}</Var> blocked
            </T>
          </span>
          <T>
            <Var>{profile.totalToolCalls}</Var> calls
          </T>
        </div>
      </div>

      <div className="divide-y divide-border/50 rounded-md border border-border/50">
        {profile.tasks.map((task) => (
          <div
            key={task.taskId}
            className="flex items-center justify-between gap-2 px-2.5 py-1.5 text-xs"
          >
            <div className="flex min-w-0 items-center gap-2">
              {task.passed ? (
                <CheckCircle2Icon className="size-3.5 shrink-0 text-success" />
              ) : (
                <XCircleIcon className="size-3.5 shrink-0 text-destructive" />
              )}
              <span className="truncate font-medium">{task.title}</span>
              <span className="hidden text-3xs text-muted-foreground sm:inline">
                {task.category}
              </span>
            </div>
            <div className="flex shrink-0 items-center gap-2 font-mono text-2xs text-muted-foreground">
              <span>{`${task.toolCalls}c`}</span>
              <span>{formatDuration(task.durationMs)}</span>
            </div>
          </div>
        ))}
      </div>
    </div>
  );
}
