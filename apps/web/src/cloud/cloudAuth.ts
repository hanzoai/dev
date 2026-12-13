import { readWebAccessToken, readWebOrgId } from "@hanzo/dev-client-runtime/team-ai";
import type { CloudChatAuth } from "@hanzo/dev-client-runtime/cloud-chat";

import { getHanzoWebAuthController } from "./hanzoWebAuth";

/**
 * The one getter for a cloud call from the web client: the machine identity (or this client's own
 * sign-in) when it has one, else the hosted session of the app that embeds Dev.
 */
export async function readCloudAuth(): Promise<CloudChatAuth> {
  const auth = getHanzoWebAuthController();
  const accessToken = await auth.getToken().catch(() => null);
  if (accessToken) return { accessToken, orgId: auth.activeOrgId };
  return { accessToken: await readWebAccessToken(), orgId: readWebOrgId() };
}
