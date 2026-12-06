import {
  EnvironmentId,
  type Desktop,
  type DesktopLinkStatus,
  type DesktopOutbox,
  type ProviderAccount,
} from "@hanzo/dev-contracts";
import { AsyncResult, Atom } from "effect/reactivity";
import { describe, expect, it, vi } from "vite-plus/test";
import { userEvent } from "vite-plus/test/browser";

import "~/index.css";
import { render } from "../../../test/render";
import { LinkedDesktopSettings } from "./LinkedDesktopSettings";

const environmentId = EnvironmentId.make("mac");

const mocks = vi.hoisted(() => ({
  statusAtom: null as unknown,
  listAtom: null as unknown,
  outboxAtom: null as unknown,
  accountsAtom: null as unknown,
  calls: [] as Array<{ readonly label: string; readonly value: unknown }>,
  account: null as unknown,
}));

vi.mock(import("~/state/environments"), async (original) => ({
  ...(await original()),
  usePrimaryEnvironmentId: () => environmentId,
}));

vi.mock(import("~/state/desktops"), async () => {
  const allowed = Atom.make(true);
  const command = (label: string) => ({ label, permissionAtom: () => allowed });
  return {
    desktopEnvironment: {
      status: () => mocks.statusAtom,
      list: () => mocks.listAtom,
      outbox: () => mocks.outboxAtom,
      accounts: () => mocks.accountsAtom,
      setSendNothing: command("setSendNothing"),
      setShared: command("setShared"),
      addAccount: command("addAccount"),
      removeAccount: command("removeAccount"),
      link: command("link"),
      unlink: command("unlink"),
      rename: command("rename"),
      revoke: command("revoke"),
    } as never,
  };
});

vi.mock(import("~/state/use-atom-command"), () => ({
  useAtomCommand: ((command: { readonly label: string }) => (value: unknown) => {
    mocks.calls.push({ label: command.label, value });
    return Promise.resolve({ _tag: "Success" });
  }) as never,
}));

vi.mock(import("~/cloud/hanzoWebAuth"), () => ({
  useAuth: (() => ({ getToken: () => Promise.resolve("web-token") })) as never,
  useHanzoWebAccounts: (() => ({ activeAccount: mocks.account })) as never,
}));

vi.mock(import("~/confirmDialog"), () => ({
  requestConfirmDialog: () => Promise.resolve(true),
}));

const thisDesktop: Desktop = {
  id: "src_1",
  kind: "desktop",
  name: "ra",
  os: "darwin",
  arch: "arm64",
  version: "1.8.4",
  state: "online",
  lastSeen: "2026-11-20T10:00:00.000Z",
  linkedAt: "2026-11-20T09:00:00.000Z",
  providers: [],
};
const body = '{\n  "at": "2026-11-20T10:00:00.000Z",\n  "version": "1.8.4",\n  "providers": []\n}';
const base: DesktopLinkStatus = {
  signedIn: true,
  deviceCode: null,
  identity: "z@hanzo.ai",
  organization: "hanzo",
  desktop: null,
  lastHeartbeatAt: null,
  level: "metadata",
  providers: [],
  report: { body, sent: false },
};

const usageBody = '{\n  "version": 1,\n  "deviceId": "src_1"\n}';

function setup(
  status: DesktopLinkStatus,
  desktops: ReadonlyArray<Desktop> = [],
  outbox: DesktopOutbox = { sendNothing: false, batches: [] },
  accounts: ReadonlyArray<ProviderAccount> = [],
) {
  mocks.outboxAtom = Atom.make(AsyncResult.success(outbox));
  mocks.accountsAtom = Atom.make(AsyncResult.success({ accounts }));
  mocks.statusAtom = Atom.make(AsyncResult.success(status));
  mocks.listAtom = Atom.make(AsyncResult.success({ desktops }));
  mocks.calls = [];
  mocks.account = null;
}

describe("LinkedDesktopSettings", () => {
  it("links this desktop when the server already holds a sign-in", async () => {
    setup(base);
    await using screen = await render(<LinkedDesktopSettings />);
    await userEvent.click(screen.getByRole("button", { name: "Link to Hanzo" }));
    expect(mocks.calls).toEqual([{ label: "link", value: { environmentId, input: {} } }]);
  });

  it("shows the link, each source, read-only provider chips and the exact heartbeat", async () => {
    setup(
      {
        ...base,
        desktop: thisDesktop,
        lastHeartbeatAt: thisDesktop.lastSeen,
        providers: [
          {
            provider: "claude",
            instance: "claude",
            kind: "login",
            state: "ready",
            plan: "max",
            shared: false,
            shareable: false,
          },
        ],
        report: { body, sent: true },
      },
      [
        thisDesktop,
        { ...thisDesktop, id: "src_2", kind: "browser", name: "Chrome", state: "offline" },
      ],
    );
    await using screen = await render(<LinkedDesktopSettings />);
    await expect.element(screen.getByText("Linked as z@hanzo.ai · org hanzo")).toBeVisible();
    await expect.element(screen.getByText("Your linked machines")).toBeVisible();
    await expect.element(screen.getByText("This machine only")).toBeVisible();
    await expect.element(screen.getByText(/"version": "1.8.4"/)).toBeVisible();
    await expect.element(screen.getByText("Chrome")).toBeVisible();

    await userEvent.click(screen.getByRole("button", { name: "Revoke" }).nth(1));
    expect(mocks.calls).toEqual([
      { label: "revoke", value: { environmentId, input: { id: "src_2" } } },
    ]);
    await userEvent.click(screen.getByRole("button", { name: "Unlink this machine" }));
    expect(mocks.calls.at(-1)).toEqual({ label: "unlink", value: { environmentId, input: {} } });
  });

  it("shows the outbox bytes, a disabled content level, and Send nothing", async () => {
    setup({ ...base, desktop: thisDesktop, report: { body, sent: true } }, [thisDesktop], {
      sendNothing: false,
      batches: [{ seq: 1, at: "2026-11-20T10:00:00.000Z", state: "sent", body: usageBody }],
    });
    await using screen = await render(<LinkedDesktopSettings />);
    await expect.element(screen.getByText(/2026-11-20T10:00:00.000Z · Sent/)).toBeVisible();
    await expect
      .element(screen.getByRole("radio", { name: "Metadata and content" }))
      .toBeDisabled();
    await userEvent.click(screen.getByRole("switch", { name: "Send nothing" }));
    expect(mocks.calls).toEqual([
      { label: "setSendNothing", value: { environmentId, input: { sendNothing: true } } },
    ]);
  });

  it("adds a key, clears the field at once, and lists only the label and fingerprint", async () => {
    setup(
      { ...base, desktop: thisDesktop, report: { body, sent: true } },
      [thisDesktop],
      undefined,
      [
        {
          id: "acc_1",
          provider: "anthropic",
          kind: "key",
          label: "work",
          fingerprint: "deadbeef",
          created: "2026-11-20T10:00:00Z",
          route: "key",
        },
      ],
    );
    await using screen = await render(<LinkedDesktopSettings />);
    await expect.element(screen.getByText("Anthropic · …beef")).toBeVisible();
    const label = screen.getByRole("textbox", { name: "Label" });
    await userEvent.fill(label, "home");
    const key = screen.getByLabelText("API key", { exact: true });
    await userEvent.fill(key, "sk-secret-value");
    await userEvent.click(screen.getByRole("button", { name: "Add key" }));
    expect(mocks.calls).toEqual([
      {
        label: "addAccount",
        value: {
          environmentId,
          input: { provider: "anthropic", label: "home", value: "sk-secret-value" },
        },
      },
    ]);
    await expect.element(key).toHaveValue("");
    await userEvent.click(screen.getByRole("button", { name: "Delete" }));
    expect(mocks.calls.at(-1)).toEqual({
      label: "removeAccount",
      value: { environmentId, input: { id: "acc_1" } },
    });
  });

  it("offers the share switch only for a shareable login, and turns it off again", async () => {
    setup(
      {
        ...base,
        desktop: thisDesktop,
        providers: [
          {
            provider: "claude",
            instance: "claude",
            kind: "login",
            state: "ready",
            shared: true,
            shareable: true,
          },
          {
            provider: "cursor",
            instance: "cursor",
            kind: "login",
            state: "ready",
            shared: false,
            shareable: false,
          },
        ],
        report: { body, sent: true },
      },
      [thisDesktop],
    );
    await using screen = await render(<LinkedDesktopSettings />);
    await expect.element(screen.getByText("This machine only")).toBeVisible();
    await userEvent.click(screen.getByRole("switch", { name: "Share with my other surfaces" }));
    expect(mocks.calls).toEqual([
      {
        label: "setShared",
        value: { environmentId, input: { instance: "claude", shared: false } },
      },
    ]);
  });
});
