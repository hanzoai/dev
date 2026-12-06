import { ThreadId, type WorktreeSetupSnapshot } from "@hanzo/dev-contracts";
import { expect, it, vi } from "vite-plus/test";

import "~/index.css";
import { act, fakeTimers, render } from "../../../test/render";
import { WorktreeSetupCard } from "./WorktreeSetupCard";

const NOW = new Date("2026-10-26T12:00:10.000Z");

function snapshot(overrides: Partial<WorktreeSetupSnapshot>): WorktreeSetupSnapshot {
  return {
    threadId: ThreadId.make("thread-1"),
    phase: "running",
    startedAt: "2026-10-26T12:00:00.000Z",
    endedAt: null,
    branch: "hanzo/feature",
    baseRef: "main",
    worktreePath: "/repo/.hanzo-dev/worktrees/feature",
    setupScript: null,
    stages: [
      {
        id: "fetch",
        status: "done",
        startedAt: "2026-10-26T12:00:00.000Z",
        endedAt: "2026-10-26T12:00:03.000Z",
        percent: null,
        detail: null,
        tail: [],
      },
      {
        id: "checkout",
        status: "running",
        startedAt: "2026-10-26T12:00:03.000Z",
        endedAt: null,
        percent: null,
        detail: null,
        tail: [],
      },
    ],
    error: null,
    sequence: 1,
    ...overrides,
  };
}

const card = (value: WorktreeSetupSnapshot) => (
  <WorktreeSetupCard snapshot={value} onCancel={null} onWorkLocally={null} onOpenTerminal={null} />
);

it("ticks the running stage while finished stages keep their duration", async () => {
  using _timers = fakeTimers();
  vi.setSystemTime(NOW);
  await using screen = await render(card(snapshot({})));
  // Assert synchronously: expect.element polls on timers these tests fake.
  const section = screen.getByRole("region", { name: "Worktree setup" });

  expect(section.element().textContent).toContain("Fetch base branch3s");
  expect(section.element().textContent).toContain("Check out files7s");

  await act(async () => {
    await vi.advanceTimersByTimeAsync(5_000);
  });
  expect(section.element().textContent).toContain("Fetch base branch3s");
  expect(section.element().textContent).toContain("Check out files12s");
});

it("stops a stage interrupted by the setup ending at the setup's end", async () => {
  using _timers = fakeTimers();
  vi.setSystemTime(NOW);
  const failed = snapshot({ phase: "failed", endedAt: "2026-10-26T12:00:05.000Z" });
  await using screen = await render(card(failed));
  const section = screen.getByRole("region", { name: "Worktree setup" });

  expect(section.element().textContent).toContain("Check out files2s");
  await act(async () => {
    await vi.advanceTimersByTimeAsync(5_000);
  });
  expect(section.element().textContent).toContain("Check out files2s");
});

it("contains long branch names, commands, and errors without horizontal overflow at 390px", async () => {
  const failed = snapshot({
    phase: "failed",
    endedAt: "2026-10-26T12:00:05.000Z",
    branch: "feature/very-long-branch-name-that-would-otherwise-overflow-narrow-mobile-viewports",
    worktreePath:
      "/Users/developer/workspace/organization/repository/.hanzo-dev/worktrees/extremely-long-path-segment",
    setupScript: {
      name: "Bootstrap",
      command:
        "pnpm install --frozen-lockfile && pnpm --filter @hanzo/dev-web run build --mode production",
      terminalId: "setup-1",
    },
    error:
      "fatal: could not create worktree at /Users/developer/workspace/organization/repository/.hanzo-dev/worktrees/extremely-long-path-segment: File exists",
  });
  await using screen = await render(
    <div data-testid="mobile-card-host" style={{ width: 390 }}>
      {card(failed)}
    </div>,
  );
  await screen.getByRole("button", { name: "Details" }).click();
  const host = screen.getByTestId("mobile-card-host").element();
  expect(host.scrollWidth).toBeLessThanOrEqual(host.clientWidth);
});
