import { describe, expect, it } from "vite-plus/test";
import type { EnvironmentProject } from "@hanzo/dev-client-runtime/state/models";
import type { EnvironmentConnectionPhase } from "@hanzo/dev-client-runtime/connection";
import { EnvironmentId } from "@hanzo/dev-contracts";
import { pullRequestFallbackEnvironment } from "./pullRequestEnvironmentFallback";

const project = (environmentId: string, id: string, canonicalKey: string) =>
  ({
    environmentId,
    id,
    repositoryIdentity: { canonicalKey },
  }) as unknown as EnvironmentProject;

const projects = [
  project("laptop", "hanzo", "github.com/hanzoai/dev"),
  project("desktop", "other", "github.com/hanzoai/other"),
  project("server", "hanzo-copy", "github.com/hanzoai/dev"),
];
const target = {
  environmentId: "laptop",
  projectId: "hanzo",
  repository: "hanzoai/dev",
  host: "github.com",
};
const environment = (
  environmentId: string,
  connectionState: EnvironmentConnectionPhase = "connected",
  isEnabled = true,
) => ({ environmentId: EnvironmentId.make(environmentId), connectionState, isEnabled });

describe("pullRequestFallbackEnvironment", () => {
  it("moves to a connected copy of the repository when the original is down", () => {
    expect(
      pullRequestFallbackEnvironment(target, projects, [
        environment("desktop"),
        environment("server"),
      ]),
    ).toEqual({ environmentId: "server", projectId: "hanzo-copy" });
  });

  it("stays put while the original is connected or nothing else holds the repository", () => {
    expect(
      pullRequestFallbackEnvironment(target, projects, [
        environment("laptop"),
        environment("server"),
      ]),
    ).toBe(null);
    expect(pullRequestFallbackEnvironment(target, projects, [environment("desktop")])).toBe(null);
  });

  it("derives the host from the original project when the route has none", () => {
    const { host: _host, ...hostless } = target;
    expect(pullRequestFallbackEnvironment(hostless, projects, [environment("server")])).toEqual({
      environmentId: "server",
      projectId: "hanzo-copy",
    });
  });
});
