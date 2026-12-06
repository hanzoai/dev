import { createFileRoute, useLocation } from "@tanstack/react-router";
import { EnvironmentId, ProviderInstanceId } from "@hanzo/dev-contracts";
import { useGT } from "gt-react";
import { useState } from "react";

import { ProviderSettingsPanel } from "../components/settings/ProviderSettingsPanel";
import { SettingsPageContainer } from "../components/settings/settingsLayout";
import { useSettingsScope } from "../components/settings/SettingsScopeContext";
import { Button } from "../components/ui/button";
import { useEmbedSettingsHost } from "../embed/settingsHost";

function SettingsProvidersRoute() {
  const target = Route.useSearch();
  const { environment, scope, connectedEnvironments } = useSettingsScope();
  const host = useEmbedSettingsHost();
  const gt = useGT();
  const hash = useLocation({ select: (location) => location.hash });
  const targetId = host?.activeTargetId ?? hash.replace(/^#/, "");
  const isCloudTarget = targetId.startsWith("host-providers-");
  const [surface, setSurface] = useState<"environment" | "cloud">("environment");
  const activeSurface = isCloudTarget ? "cloud" : surface;

  if (!environment || connectedEnvironments.length === 0) {
    if (host?.providersFallback) {
      return <SettingsPageContainer>{host.providersFallback}</SettingsPageContainer>;
    }
    return (
      <p className="p-8 text-sm text-muted-foreground">
        {scope.kind === "environment"
          ? gt("Reconnect {label} to set up its providers.", { label: scope.label })
          : gt("Connect an environment to set up its providers.")}
      </p>
    );
  }

  const environmentPanel = (
    <ProviderSettingsPanel
      environmentId={environment.environmentId}
      {...(target.instanceId ? { instanceId: target.instanceId } : {})}
      projectIds={
        scope.kind === "project" || scope.kind === "checkout"
          ? scope.members
              .filter((member) => member.environmentId === environment.environmentId)
              .map((member) => member.id)
          : []
      }
      scoped
    />
  );

  if (!host?.providersFallback) {
    return environmentPanel;
  }

  return (
    <div className="flex min-h-0 flex-1 flex-col">
      <div
        role="tablist"
        aria-label={gt("Provider configuration scope")}
        data-slot="providers-surface-tabs"
        className="flex shrink-0 items-center gap-1.5 border-b border-border/60 px-4 py-2 sm:px-6"
      >
        <Button
          type="button"
          role="tab"
          size="xs"
          variant={activeSurface === "environment" ? "secondary" : "ghost"}
          aria-selected={activeSurface === "environment"}
          onClick={() => setSurface("environment")}
        >
          {environment.label}
        </Button>
        <Button
          type="button"
          role="tab"
          size="xs"
          variant={activeSurface === "cloud" ? "secondary" : "ghost"}
          aria-selected={activeSurface === "cloud"}
          onClick={() => setSurface("cloud")}
        >
          {gt("Hanzo Cloud")}
        </Button>
      </div>
      {activeSurface === "cloud" ? (
        <SettingsPageContainer>{host.providersFallback}</SettingsPageContainer>
      ) : (
        environmentPanel
      )}
    </div>
  );
}

export const Route = createFileRoute("/_chat/settings/providers")({
  validateSearch: (raw: Record<string, unknown>) => ({
    ...(typeof raw.environmentId === "string" && raw.environmentId.trim()
      ? { environmentId: EnvironmentId.make(raw.environmentId) }
      : {}),
    ...(typeof raw.instanceId === "string" && raw.instanceId.trim()
      ? { instanceId: ProviderInstanceId.make(raw.instanceId) }
      : {}),
  }),
  component: SettingsProvidersRoute,
});
