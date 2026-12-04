import { workspaceAreaProps } from "../lib/workspaceFocus";
import { Outlet, createFileRoute, redirect, useLocation } from "@tanstack/react-router";
import { useEffect, useState, type ReactNode } from "react";
import { T, useGT, useMessages, Var } from "gt-react";
import { RotateCcwIcon, XIcon } from "lucide-react";
import { Button } from "../components/ui/button";
import { Tooltip, TooltipPopup, TooltipTrigger } from "../components/ui/tooltip";
import { useSettingsRestore } from "../components/settings/SettingsPanels";
import { useEmbedSettingsHost } from "../embed/settingsHost";

import { AppRouteModal, AppRouteModalClose } from "../components/AppRouteModal";
import { SettingsBreadcrumb } from "../components/settings/SettingsBreadcrumb";
import { SettingsSidebarNav } from "../components/settings/SettingsSidebarNav";
import {
  SettingsScopeProvider,
  useSettingsScope,
} from "../components/settings/SettingsScopeContext";
import { useEnvironments } from "../state/environments";
import { SettingsScopeNotice } from "../components/settings/SettingsScopeNotice";
import { SETTINGS_DEVICE_ONLY_PATHS } from "../components/settings/SettingsScopeSentence";
import {
  scrollToSettingsTarget,
  SettingsPageContainer,
  SettingsRow,
  SettingsSection,
} from "../components/settings/settingsLayout";
import {
  retainSettingsScope,
  validateSettingsRouteSearch,
} from "../components/settings/settingsScopeNavigation";
import {
  getSettingsSearchTargetScope,
  getThreadAutoSettlementSearchAvailability,
  isSettingsSearchScopeAvailable,
  movedSettingsPath,
} from "../components/settings/settingsSearch";

function RestoreDeviceDefaultsButton({ onRestored }: { onRestored: () => void }) {
  const { changedSettingLabels, restoreDefaults } = useSettingsRestore(onRestored);
  return (
    <Button
      size="xs"
      variant="ghost"
      disabled={changedSettingLabels.length === 0}
      onClick={() => void restoreDefaults()}
    >
      <RotateCcwIcon className="size-3.5 shrink-0" />
      <span className="max-sm:sr-only">
        <T>Restore device defaults</T>
      </span>
    </Button>
  );
}

function SettingsScopeBoundary({ pathname, children }: { pathname: string; children: ReactNode }) {
  const { scope, connectedEnvironments } = useSettingsScope();
  const { environments } = useEnvironments();
  const host = useEmbedSettingsHost();
  const gt = useGT();
  const m = useMessages();
  const hash = useLocation({ select: (location) => location.hash });
  const searchTarget = getSettingsSearchTargetScope(hash);
  const autoSettlementAvailability = searchTarget?.requiresThreadAutoSettlement
    ? getThreadAutoSettlementSearchAvailability(environments, scope)
    : null;
  if (
    scope.kind !== "unavailable" &&
    searchTarget &&
    autoSettlementAvailability &&
    !autoSettlementAvailability.isTargetAvailable
  ) {
    return (
      <SettingsScopeNotice
        target="environment"
        targetId={hash}
        eligibleEnvironmentIds={autoSettlementAvailability.eligibleEnvironmentIds}
      >
        {autoSettlementAvailability.eligibleEnvironmentIds.length > 0
          ? gt("{title} requires a supporting environment. Choose one to continue.", {
              title: m(searchTarget.title),
            })
          : gt(
              "{title} requires a supporting environment. Connect or update an environment to continue.",
              { title: m(searchTarget.title) },
            )}
      </SettingsScopeNotice>
    );
  }
  if (
    scope.kind !== "unavailable" &&
    searchTarget &&
    !isSettingsSearchScopeAvailable(searchTarget.scope, scope.kind)
  ) {
    const target =
      searchTarget.scope === "environment" ||
      searchTarget.scope === "project" ||
      searchTarget.scope === "checkout"
        ? searchTarget.scope
        : "all";
    return (
      <SettingsScopeNotice target={target} targetId={hash}>
        {gt(
          "{title} is not available for the selected target. Choose its owning scope to continue.",
          { title: m(searchTarget.title) },
        )}
      </SettingsScopeNotice>
    );
  }
  if (SETTINGS_DEVICE_ONLY_PATHS.has(pathname) || pathname === "/settings/projects") {
    return children;
  }
  if (pathname === "/settings/providers" && host?.providersFallback) {
    return children;
  }
  if (scope.kind === "unavailable")
    return (
      <SettingsPageContainer>
        <p className="text-sm text-muted-foreground">{scope.message}</p>
      </SettingsPageContainer>
    );
  if (scope.kind === "environment" && connectedEnvironments.length === 0) {
    return (
      <SettingsPageContainer>
        <p className="text-sm text-muted-foreground">
          <T>
            Reconnect <Var>{scope.label}</Var> to change its settings.
          </T>
        </p>
      </SettingsPageContainer>
    );
  }
  return children;
}

function UnknownSettingsSectionNotice({
  unknownPath,
  onReturnToGeneral,
}: {
  readonly unknownPath: string;
  readonly onReturnToGeneral: () => void;
}) {
  const gt = useGT();
  return (
    <SettingsPageContainer>
      <SettingsSection title={gt("Settings section unavailable")} data-slot="settings-unknown-path">
        <SettingsRow
          title={gt("This settings panel is not available")}
          description={gt(
            "No settings panel is registered for {path} in this workspace. Choose a section from the sidebar or open General settings.",
            { path: unknownPath },
          )}
          control={
            <Button size="sm" variant="outline" onClick={onReturnToGeneral}>
              {gt("Open General settings")}
            </Button>
          }
        />
      </SettingsSection>
    </SettingsPageContainer>
  );
}

function SettingsContentLayout() {
  const gt = useGT();
  const contentArea = workspaceAreaProps("settings", 1, gt("Settings content"));
  const location = useLocation();
  const host = useEmbedSettingsHost();
  const { search, environment } = useSettingsScope();
  const activeExtra =
    host?.activeExtraPath != null
      ? (host.extraSections.find((section) => section.path === host.activeExtraPath) ?? null)
      : null;
  const unknownPath = host?.unknownPath ?? null;
  const activePathname = unknownPath ?? activeExtra?.path ?? location.pathname;
  const contentScopeKey =
    activePathname === "/settings/diagnostics" || activePathname === "/settings/providers"
      ? environment?.environmentId
      : JSON.stringify(search);
  const [restoreSignal, setRestoreSignal] = useState(0);

  // Scroll to and pulse-highlight host-owned settings targets (inside extra sections or host slots
  // on built-in pages such as Usage / Providers) when navigated to via search or deep-link hash.
  const hostTargetId =
    host?.activeTargetId ?? (location.hash ? location.hash.replace(/^#/, "") : null);
  // oxlint-disable-next-line hanzo/no-unreasoned-state-sync -- scrolls to host-rendered setting DOM targets after mount/lazy load
  useEffect(() => {
    if (!hostTargetId) return;
    // Built-in routes with non-host IDs are already handled by SettingsSearchTargetProvider.
    if (!activeExtra && !hostTargetId.startsWith("host-")) return;
    let cancelled = false;
    let attempts = 0;
    let frame = 0;
    const tryScroll = () => {
      if (cancelled) return;
      if (scrollToSettingsTarget(hostTargetId, { highlight: true })) {
        host?.onTargetHandled?.();
        return;
      }
      attempts += 1;
      if (attempts < 30) {
        frame = window.requestAnimationFrame(tryScroll);
      }
    };
    frame = window.requestAnimationFrame(tryScroll);
    return () => {
      cancelled = true;
      window.cancelAnimationFrame(frame);
    };
  }, [activeExtra, host, hostTargetId]);

  // oxlint-disable-next-line hanzo/no-unreasoned-state-sync -- binds Escape to close inline embedded settings when focus is outside inputs and nested dialogs
  useEffect(() => {
    if (!host?.inline || !host.onClose) return;
    const onClose = host.onClose;
    const onKeyDown = (event: globalThis.KeyboardEvent) => {
      if (event.defaultPrevented || event.isComposing || event.key !== "Escape") return;
      const target = event.target;
      if (
        target instanceof HTMLElement &&
        (target.tagName === "INPUT" ||
          target.tagName === "TEXTAREA" ||
          target.tagName === "SELECT" ||
          target.isContentEditable ||
          target.closest(
            '[role="dialog"]:not([data-app-modal]), [aria-modal="true"]:not([data-app-modal]), [data-slot$="popup"]:not([data-app-modal]), [data-keybinding-capture]',
          ) !== null)
      ) {
        return;
      }
      event.preventDefault();
      onClose();
    };
    window.addEventListener("keydown", onKeyDown);
    return () => window.removeEventListener("keydown", onKeyDown);
  }, [host]);

  const body = (
    <div className="relative flex min-h-0 min-w-0 flex-1">
      <SettingsSidebarNav pathname={activePathname} />
      <div {...contentArea} className="flex min-h-0 min-w-0 flex-1 flex-col">
        <header className="flex h-12 shrink-0 items-center gap-3 border-b ps-5 pe-2">
          <SettingsBreadcrumb pathname={activePathname} />
          <div className="ms-auto flex shrink-0 items-center gap-1">
            {activePathname === "/settings/general" ? (
              <RestoreDeviceDefaultsButton
                onRestored={() => setRestoreSignal((value) => value + 1)}
              />
            ) : null}
            {host?.inline ? (
              host.onClose ? (
                <Tooltip>
                  <TooltipTrigger
                    render={
                      <Button
                        size="icon-sm"
                        variant="ghost"
                        aria-label={gt("Close")}
                        onClick={host.onClose}
                      />
                    }
                  >
                    <XIcon />
                  </TooltipTrigger>
                  <TooltipPopup side="bottom">
                    <T>Close (Esc)</T>
                  </TooltipPopup>
                </Tooltip>
              ) : null
            ) : (
              <AppRouteModalClose />
            )}
          </div>
        </header>
        <div key={`${contentScopeKey}:${restoreSignal}`} className="min-h-0 flex flex-1 flex-col">
          {unknownPath ? (
            <UnknownSettingsSectionNotice
              unknownPath={unknownPath}
              onReturnToGeneral={() => {
                host?.onSelectExtraPath(null, null);
                host?.onPathChange?.("/settings/general", { replace: true });
              }}
            />
          ) : activeExtra ? (
            <div
              data-settings-extra={activeExtra.path}
              className="min-h-0 flex flex-1 flex-col overflow-y-auto"
            >
              {activeExtra.render()}
            </div>
          ) : (
            <SettingsScopeBoundary pathname={location.pathname}>
              <Outlet />
            </SettingsScopeBoundary>
          )}
        </div>
      </div>
    </div>
  );

  if (host?.inline) {
    return (
      <div
        data-dev-settings=""
        data-app-modal=""
        aria-label={gt("Settings")}
        className="relative flex size-full min-h-0 min-w-0 flex-1 flex-col overflow-hidden bg-background text-foreground"
      >
        {body}
      </div>
    );
  }

  return <AppRouteModal label={gt("Settings")}>{body}</AppRouteModal>;
}

function SettingsRouteLayout() {
  const rawSearch = Route.useSearch();
  const navigate = Route.useNavigate();
  const pathname = useLocation({ select: (location) => location.pathname });
  return (
    <SettingsScopeProvider
      search={rawSearch}
      singleEnvironment={pathname === "/settings/providers" || pathname === "/settings/secrets"}
      deviceOnly={SETTINGS_DEVICE_ONLY_PATHS.has(pathname)}
      onChange={(next) => {
        // Send every axis so retain middleware recognizes "all" as an explicit target.
        void navigate({
          to: pathname,
          search: () => ({
            project: next.project,
            machine: next.machine,
            checkout: next.checkout,
          }),
          hash: "",
          resetScroll: false,
        });
      }}
    >
      <SettingsContentLayout />
    </SettingsScopeProvider>
  );
}

export const Route = createFileRoute("/_chat/settings")({
  validateSearch: validateSettingsRouteSearch,
  search: { middlewares: [retainSettingsScope] },
  beforeLoad: async ({ location }) => {
    if (location.pathname === "/settings") {
      throw redirect({ to: "/settings/general", replace: true });
    }
    const moved = movedSettingsPath(location.pathname, location.hash);
    if (moved) throw redirect({ to: moved, search: true, hash: true, replace: true });
  },
  component: SettingsRouteLayout,
});
