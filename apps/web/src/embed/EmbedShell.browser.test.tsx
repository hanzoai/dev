import { describe, expect, it } from "vite-plus/test";
import { page, userEvent } from "vite-plus/test/browser";

import "~/index.css";
import { requestConfirmDialog, resetConfirmDialogForTests } from "../confirmDialog";
import { act, render } from "../../test/render";
import { createSlot, EmbedContext } from "./context";
import { EmbedShell } from "./EmbedShell";

describe("EmbedShell", () => {
  it("mounts ConfirmDialogHost even when settingsHost is null so workspace confirmations resolve", async () => {
    resetConfirmDialogForTests();
    const threads = createSlot();
    const workspace = createSlot();

    using _cleanup = {
      [Symbol.dispose]() {
        workspace.set(null);
        resetConfirmDialogForTests();
      },
    };

    await using _screen = await render(
      <EmbedContext.Provider
        value={{
          runtime: null,
          router: {} as never,
          slots: { threads, workspace },
        }}
      >
        <div ref={(el) => workspace.set(el)} />
        <EmbedShell>
          <div data-testid="embedded-workspace-child">Workspace active</div>
        </EmbedShell>
      </EmbedContext.Provider>,
      { router: false },
    );

    await expect.element(page.getByTestId("embedded-workspace-child")).toBeVisible();

    let pending: Promise<boolean> | undefined;
    await act(() => {
      pending = requestConfirmDialog("Delete this thread?\nThis cannot be undone.");
    });
    expect(pending).toBeDefined();

    await expect.element(page.getByRole("alertdialog")).toBeVisible();
    await expect.element(page.getByText("Delete this thread?")).toBeVisible();
    await expect.element(page.getByText("This cannot be undone.")).toBeVisible();

    await userEvent.click(page.getByRole("button", { name: "Confirm", exact: true }));
    await expect(pending).resolves.toBe(true);
  });
});
