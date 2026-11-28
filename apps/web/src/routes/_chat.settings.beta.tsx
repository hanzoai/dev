import { createFileRoute, redirect } from "@tanstack/react-router";

import { movedSettingsPath } from "../components/settings/settingsSearch";

// Renamed to /settings/labs; preserves query scope and hash anchors on redirect.
export const Route = createFileRoute("/_chat/settings/beta")({
  beforeLoad: ({ location }) => {
    const to = movedSettingsPath(location.pathname, location.hash) ?? "/settings/labs";
    throw redirect({ to, search: true, hash: true, replace: true });
  },
});
