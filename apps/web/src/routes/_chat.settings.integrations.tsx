import { createFileRoute, redirect } from "@tanstack/react-router";

import { movedSettingsPath } from "../components/settings/settingsSearch";

// Renamed to /settings/browser in standalone Dev; hosts may map /settings/integrations to a host section.
export const Route = createFileRoute("/_chat/settings/integrations")({
  beforeLoad: ({ location }) => {
    const to = movedSettingsPath(location.pathname, location.hash) ?? "/settings/browser";
    throw redirect({ to, search: true, hash: true, replace: true });
  },
});
