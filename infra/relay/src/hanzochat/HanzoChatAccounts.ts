import { hmac } from "@noble/hashes/hmac";
import { sha256 } from "@noble/hashes/sha2";
import * as Context from "effect/Context";
import * as DateTime from "effect/DateTime";
import * as Effect from "effect/Effect";
import * as Layer from "effect/Layer";
import * as Redacted from "effect/Redacted";
import * as Schema from "effect/Schema";
import * as Base64Url from "effect/encoding/Base64Url";
import * as HttpClient from "effect/http/HttpClient";
import * as HttpClientRequest from "effect/http/HttpClientRequest";
import * as HttpClientResponse from "effect/http/HttpClientResponse";
import { RelayHanzoChatLink } from "@hanzo/dev-contracts/relay";

import * as RelayConfiguration from "../Config.ts";

const LINK_TOKEN_TTL_SECONDS = 10 * 60;
const HANZOCHAT_REQUEST_TIMEOUT = "5 seconds";

const decodeLinkResponse = Schema.decodeUnknownEffect(
  Schema.Struct({ link: Schema.NullOr(RelayHanzoChatLink) }),
);

export class HanzoChatNotConfigured extends Schema.TaggedError<HanzoChatNotConfigured>()(
  "HanzoChatNotConfigured",
  {},
) {
  override get message(): string {
    return "Hanzo Chat linking is not configured on this relay";
  }
}

export class AccountEmailMissing extends Schema.TaggedError<AccountEmailMissing>()(
  "AccountEmailMissing",
  {},
) {
  override get message(): string {
    return "The signed-in account's access token carries no email";
  }
}

export class HanzoChatRequestFailed extends Schema.TaggedError<HanzoChatRequestFailed>()(
  "HanzoChatRequestFailed",
  {
    operation: Schema.Literals(["get-link", "unlink"]),
    cause: Schema.Defect(),
  },
) {
  override get message(): string {
    return `Hanzo Chat '${this.operation}' request failed`;
  }
}

/**
 * Bridge to Hanzo Chat. Hanzo Chat owns the account link; the relay
 * signs link requests and asks Hanzo Chat for the linked account's plan.
 */
export class HanzoChatAccounts extends Context.Service<
  HanzoChatAccounts,
  {
    readonly available: boolean;
    readonly createLinkUrl: (input: {
      readonly userId: string;
      readonly email: string | undefined;
    }) => Effect.Effect<string, HanzoChatNotConfigured | AccountEmailMissing>;
    readonly getLink: (input: {
      readonly userId: string;
    }) => Effect.Effect<RelayHanzoChatLink | null, HanzoChatNotConfigured | HanzoChatRequestFailed>;
    readonly unlink: (input: {
      readonly userId: string;
    }) => Effect.Effect<void, HanzoChatNotConfigured | HanzoChatRequestFailed>;
  }
>()("hanzo-dev-relay/hanzochat/HanzoChatAccounts") {}

/** Token format shared with Hanzo Chat: `<base64url JSON payload>.<base64url HMAC-SHA256>`. */
export const signLinkToken = (
  secret: string,
  payload: { readonly sub: string; readonly email: string; readonly exp: number },
) => {
  const encoded = Base64Url.encode(JSON.stringify({ v: 1, ...payload }));
  const signature = hmac(
    sha256,
    new TextEncoder().encode(secret),
    new TextEncoder().encode(encoded),
  );
  return `${encoded}.${Base64Url.encode(signature)}`;
};

export const make = Effect.gen(function* () {
  const config = yield* RelayConfiguration.RelayConfiguration;
  const client = yield* HttpClient.HttpClient;
  const settings = config.hanzoChat;

  const requireSettings = settings
    ? Effect.succeed(settings)
    : Effect.fail(new HanzoChatNotConfigured());

  // The timeout covers the body read so a stalled response still fails fast.
  const post = Effect.fn("relay.hanzochat.post")(function* (
    operation: HanzoChatRequestFailed["operation"],
    path: string,
    userId: string,
  ) {
    const { baseUrl, linkSecret } = yield* requireSettings;
    return yield* HttpClientRequest.post(new URL(path, baseUrl).toString()).pipe(
      HttpClientRequest.bearerToken(Redacted.value(linkSecret)),
      HttpClientRequest.bodyJsonUnsafe({ userId }),
      client.execute,
      Effect.flatMap(HttpClientResponse.filterStatusOk),
      Effect.flatMap((response) => response.json),
      Effect.timeout(HANZOCHAT_REQUEST_TIMEOUT),
      Effect.mapError((cause) => new HanzoChatRequestFailed({ operation, cause })),
    );
  });

  return HanzoChatAccounts.of({
    available: settings !== undefined,
    createLinkUrl: Effect.fn("relay.hanzochat.create_link_url")(function* (input) {
      const { baseUrl, linkSecret } = yield* requireSettings;
      const email = input.email;
      if (!email) return yield* new AccountEmailMissing();
      const now = yield* DateTime.now;
      const token = signLinkToken(Redacted.value(linkSecret), {
        sub: input.userId,
        email,
        exp: Math.floor(now.epochMilliseconds / 1_000) + LINK_TOKEN_TTL_SECONDS,
      });
      const url = new URL("/link/hanzodev", baseUrl);
      url.searchParams.set("token", token);
      return url.toString();
    }),
    getLink: Effect.fn("relay.hanzochat.get_link")(function* (input) {
      const body = yield* post("get-link", "/api/hanzo/link", input.userId);
      const decoded = yield* decodeLinkResponse(body).pipe(
        Effect.mapError((cause) => new HanzoChatRequestFailed({ operation: "get-link", cause })),
      );
      return decoded.link;
    }),
    unlink: Effect.fn("relay.hanzochat.unlink")(function* (input) {
      yield* post("unlink", "/api/hanzo/unlink", input.userId);
    }),
  });
});

export const layer = Layer.effect(HanzoChatAccounts, make);
