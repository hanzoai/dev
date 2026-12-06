export const CLOUD_CHAT_BASE_URL: string;
export const DEFAULT_MODEL_ID: string;
export const FALLBACK_MODELS: ReadonlyArray<CloudChatModel>;

export interface CloudChatModel {
  readonly id: string;
  readonly label: string;
  readonly provider?: string | undefined;
  readonly inputs?: ReadonlyArray<string> | undefined;
}

export type CloudChatAttachment =
  | { readonly kind: "image"; readonly dataUrl: string }
  | { readonly kind: "text"; readonly name: string; readonly text: string }
  | { readonly kind: "file"; readonly name: string; readonly dataUrl: string };

export type WebSearchMode = "off" | "auto" | "on";

export interface CloudChatMessage {
  readonly role: "user" | "assistant";
  readonly content: string;
  readonly attachments?: ReadonlyArray<CloudChatAttachment> | undefined;
}

export interface CloudChatAuth {
  readonly accessToken: string | null;
  readonly orgId?: string | null;
  readonly userId?: string | null;
}

export interface CloudChatOptions {
  readonly fetch?: (input: string, init?: RequestInit) => Promise<Response>;
  readonly baseUrl?: string;
}

export interface LocalChatModel {
  readonly id: string;
  readonly engine?: string | undefined;
}

export interface LocalChatHost {
  models(): Promise<ReadonlyArray<LocalChatModel>>;
  chat(input: {
    readonly model: string;
    readonly messages: ReadonlyArray<CloudChatMessage>;
    readonly onDelta: (text: string) => void;
    readonly signal?: AbortSignal | undefined;
  }): Promise<string>;
}

export function withAuto(models: ReadonlyArray<CloudChatModel>): ReadonlyArray<CloudChatModel>;
export function parseChatModels(body: unknown): ReadonlyArray<CloudChatModel>;
export function pickDefaultModel(models: ReadonlyArray<CloudChatModel>): string;
export function listChatModels(
  auth: CloudChatAuth,
  options?: CloudChatOptions,
): Promise<ReadonlyArray<CloudChatModel>>;
export function streamChatReply(input: {
  readonly auth: CloudChatAuth;
  readonly model: string;
  readonly messages: ReadonlyArray<CloudChatMessage>;
  readonly onDelta: (text: string) => void;
  readonly effort?: string | null;
  readonly system?: string | undefined;
  readonly webSearch?: WebSearchMode | undefined;
  readonly signal?: AbortSignal | undefined;
  readonly options?: CloudChatOptions;
}): Promise<string>;
export function createLocalChatHost(input: {
  readonly baseUrl: string;
  readonly bearer: string | null;
  readonly fetch?: (input: string, init?: RequestInit) => Promise<Response>;
}): LocalChatHost;
export function isLocalChatSlug(slug: string): boolean;
export function localChatSlug(id: string): string;
export function localChatModelId(slug: string): string;
export function createCloudChatController(input: {
  readonly getAuth: () => Promise<CloudChatAuth>;
  readonly options?: CloudChatOptions;
  readonly store?: unknown;
  readonly local?: () => LocalChatHost | null;
  readonly createKey?: () => string;
  readonly now?: () => number;
}): {
  getState(): Record<string, unknown>;
  subscribe(listener: () => void): () => void;
  loadModels(): Promise<void>;
  loadLocalModels(): Promise<void>;
  selectModel(id: string, effort?: string | null): void;
  send(
    prompt: string,
    attachments?: ReadonlyArray<CloudChatAttachment>,
    turn?: Record<string, unknown>,
  ): Promise<void>;
  abort(key?: string): void;
  cancelQueuedTurn(id: string): void;
  loadThreads(): Promise<void>;
  openThread(key: string): Promise<void>;
  open(threadId: string): Promise<void>;
  renameThread(key: string, title: string): Promise<void>;
  pinThread(key: string, pinned: boolean): Promise<void>;
  deleteThread(key: string): Promise<void>;
  setGhost(on: boolean): void;
  reset(): void;
};
