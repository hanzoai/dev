import { SIGNED_OUT } from "@hanzo/dev-usage/account";
import { describe, expect, it } from "vite-plus/test";

import en from "../../i18n/translations/en.json";

describe("the signed-out sentence", () => {
  it("is the one the usage readers write and the panel translates", () => {
    expect(Object.values(en)).toContain(SIGNED_OUT);
    expect(SIGNED_OUT).toBe("signed out — sign in");
  });
});
