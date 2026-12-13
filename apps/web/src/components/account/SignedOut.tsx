import { useGT } from "gt-react";

import { getHanzoWebAuthController } from "../../cloud/hanzoWebAuth";
import { Button } from "../ui/button";

/** What a refused sign-in says, wherever it is refused: one sentence and the one action that signs in. */
export function SignedOut({ action = true }: { readonly action?: boolean }) {
  const gt = useGT();
  return (
    <div className="flex flex-wrap items-center justify-between gap-2" role="status">
      {/* oxlint-disable-next-line hanzo/no-em-dash-copy -- the one sentence an unsigned-in account says is specified with this dash */}
      <p className="text-xs text-muted-foreground">{gt("signed out — sign in")}</p>
      {action ? (
        <Button
          size="xs"
          variant="outline"
          onClick={() => void getHanzoWebAuthController().startOAuthSignIn()}
        >
          {gt("Sign in")}
        </Button>
      ) : null}
    </div>
  );
}
