// @effect-diagnostics nodeBuiltinImport:off globalDate:off
import { assert, describe, it } from "@effect/vitest";
import * as NodeFSP from "node:fs/promises";
import * as NodeOS from "node:os";
import * as NodePath from "node:path";

import { defaultUsageSettings, isSignedOut } from "@hanzo/dev-usage";

import { createUsageRuntime } from "./UsageRuntime.ts";

const tmp = () => NodeFSP.mkdtemp(NodePath.join(NodeOS.tmpdir(), "usage-runtime-"));

describe("UsageRuntime", () => {
  it("persists settings privately and serves a tray model without credentials", async () => {
    const stateDir = await tmp();
    const home = await tmp();
    const runtime = createUsageRuntime(stateDir, { platform: "linux", home, env: {} });

    await runtime.saveSettings({
      ...defaultUsageSettings,
      providers: {
        hanzo: { enabled: true },
        claude: { enabled: false },
        codex: { enabled: false },
        copilot: { enabled: false },
      },
    });
    const file = NodePath.join(stateDir, "usage-settings.json");
    assert.strictEqual((await NodeFSP.stat(file)).mode & 0o777, 0o600);

    const again = createUsageRuntime(stateDir, { platform: "linux", home, env: {} });
    assert.strictEqual((await again.settings()).providers.hanzo?.enabled, true);

    const { tray, alerts } = await again.tray(
      async () => ({ instances: [], local: [], cost: [] }),
      new Date("2026-11-20T12:00:00Z"),
    );
    assert.deepStrictEqual(alerts, []);
    assert.match(tray.lines[0] ?? "", /^Hanzo: /);
    assert.strictEqual(tray.title, "");
  });

  it("does not serve a summary across a sign-out the CLI did in a terminal", async () => {
    const stateDir = await tmp();
    const home = await tmp();
    const facts = { platform: "linux", home, env: {} };
    const dir = NodePath.join(home, ".local", "share", "hanzo");
    await NodeFSP.mkdir(dir, { recursive: true });
    const vault = NodePath.join(dir, "credentials");
    const token = [
      "h",
      Buffer.from(JSON.stringify({ owner: "hanzo", name: "z", exp: 4_102_444_800 })).toString(
        "base64url",
      ),
      "s",
    ].join(".");
    await NodeFSP.writeFile(
      vault,
      JSON.stringify({
        "hanzo/hanzo/z": JSON.stringify({ access_token: token, refresh_token: "r" }),
      }),
    );
    const runtime = createUsageRuntime(stateDir, facts);
    await runtime.saveSettings({
      ...defaultUsageSettings,
      providers: {
        hanzo: { enabled: true },
        claude: { enabled: false },
        codex: { enabled: false },
        copilot: { enabled: false },
      },
    });
    let reads = 0;
    const readings = async () => {
      reads += 1;
      return { instances: [], local: [], cost: [], hanzoIdentities: async () => [] };
    };
    await runtime.summary(readings);
    await runtime.summary(readings);
    assert.strictEqual(reads, 1);

    await NodeFSP.unlink(vault);
    const after = await runtime.summary(readings);
    assert.strictEqual(reads, 2);
    const rows = after.snapshots.filter((row) => row.provider === "hanzo");
    assert.strictEqual(rows.length, 1);
    assert.isTrue(isSignedOut(rows[0]!));
  });
});
