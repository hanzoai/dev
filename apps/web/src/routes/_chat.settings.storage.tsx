import { createFileRoute, redirect } from "@tanstack/react-router";

import { movedSettingsPath } from "../components/settings/settingsSearch";

// Renamed to /settings/maintenance (with worktree anchors redirected to /settings/worktrees).
export const Route = createFileRoute("/_chat/settings/storage")({
  beforeLoad: ({ location }) => {
    const to = movedSettingsPath(location.pathname, location.hash) ?? "/settings/maintenance";
    throw redirect({ to, search: true, hash: true, replace: true });
  },
});
