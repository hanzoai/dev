import { type CSSProperties, memo } from "react";

import {
  normalizeProviderAccentColor,
  providerAccentForegroundColor,
  providerInstanceInitials,
} from "@hanzo/dev-client-runtime/state/provider-instance-display";

import { CloudIcon, LaptopIcon } from "lucide-react";
import { ProviderDriverKind } from "@hanzo/dev-contracts";
import {
  AnthropicIcon,
  AntigravityIcon,
  ClaudeAI,
  Icon,
  OllamaIcon,
  OpenAI,
  OpenRouterIcon,
  QwenIcon,
  ZooIcon,
} from "../Icons";

function normalizeModelSlugForBrand(slug: string): string {
  let bare = slug.trim().toLowerCase();
  const deviceMatch = bare.match(/^(?:device|team):[^:]+:[^:]+:(.+)$/);
  if (deviceMatch?.[1]) {
    bare = deviceMatch[1];
  } else {
    bare = bare.replace(/^(local|device|team):/, "");
  }
  // Strip filesystem directory prefixes like /Users/a/.hanzo/models/Qwen4-35B-A3B-3bit-text
  if (bare.startsWith("/") || bare.includes("/models/")) {
    bare = bare.split("/").pop() ?? bare;
  }
  return bare;
}

/** True for Zoo Labs / ZenLM models (cloud `zen7*`, `zen6*`, `zoo/*`, or local `local:zen-*`). */
export function isZooZenModel(slug: string, subProvider?: string | null): boolean {
  const bare = normalizeModelSlugForBrand(slug).replace(/^(zoo|zooai|zenlm|hanzo)\//, "");
  if (/^(zen(\d|[-_:]|$)|zoo(\d|[-_:]|$))/.test(bare)) return true;
  if (subProvider && /^(zoo|zenlm|zen\b)/i.test(subProvider.trim())) return true;
  return false;
}

/** True for Qwen models (local `qwen4*`, `qwen3*`, filesystem paths, `local:qwen*`, or cloud `qwen/*`). */
export function isQwenModel(slug: string, subProvider?: string | null): boolean {
  const bare = normalizeModelSlugForBrand(slug).replace(/^(alibaba|qwen|ollama|lmstudio|dashscope)\//, "");
  if (/^qwen(\d|[-_.:/]|$)/.test(bare)) return true;
  if (subProvider && /^qwen\b/i.test(subProvider.trim())) return true;
  return false;
}

import { cn } from "~/lib/utils";
import { Wordmark } from "../Wordmark";
import { providerClients } from "../settings/providerDriverMeta";
import { ProviderPackageIcon } from "./ProviderPackageIcon";
import {
  AcpRegistryAgentIcon,
  officialAcpRegistryIconUrlForAgentId,
  resolveOfficialAcpRegistryIconUrl,
} from "../settings/AcpRegistryIcon";

const PROVIDER_ICON_BY_PROVIDER: Partial<Record<ProviderDriverKind, Icon>> = {
  [ProviderDriverKind.make("hanzo")]: Wordmark,
  [ProviderDriverKind.make("hanzoGen")]: Wordmark,
  [ProviderDriverKind.make("codex")]: OpenAI,
  [ProviderDriverKind.make("claudeAgent")]: ClaudeAI,
  [ProviderDriverKind.make("antigravity")]: AntigravityIcon,
  // Text generators, by the service they reach (see textGeneratorBrand).
  [ProviderDriverKind.make("openai")]: OpenAI,
  [ProviderDriverKind.make("anthropic")]: AnthropicIcon,
  [ProviderDriverKind.make("openrouter")]: OpenRouterIcon,
  [ProviderDriverKind.make("local")]: LaptopIcon as unknown as Icon,
  [ProviderDriverKind.make("hanzo-local")]: LaptopIcon as unknown as Icon,
  [ProviderDriverKind.make("ollama")]: OllamaIcon,
  [ProviderDriverKind.make("qwen")]: QwenIcon,
  [ProviderDriverKind.make("zoo")]: ZooIcon,
};

const PROVIDER_TEXT_COLOR_BY_PROVIDER: Partial<Record<ProviderDriverKind, string>> = {
  [ProviderDriverKind.make("hanzo")]: "text-black dark:text-white",
  [ProviderDriverKind.make("hanzoGen")]: "text-black dark:text-white",
  [ProviderDriverKind.make("codex")]: "text-black dark:text-white",
  [ProviderDriverKind.make("claudeAgent")]: "text-[#d97757]",
  [ProviderDriverKind.make("antigravity")]: "text-[#5b87bf]",
  [ProviderDriverKind.make("openai")]: "text-black dark:text-white",
  [ProviderDriverKind.make("anthropic")]: "text-black dark:text-white",
  [ProviderDriverKind.make("openrouter")]: "text-black dark:text-white",
  [ProviderDriverKind.make("local")]: "text-black dark:text-white",
  [ProviderDriverKind.make("hanzo-local")]: "text-black dark:text-white",
  [ProviderDriverKind.make("ollama")]: "text-black dark:text-white",
};

const BUNDLED_LOGO_COLOR_BY_PROVIDER: Partial<Record<ProviderDriverKind, string>> = {
  [ProviderDriverKind.make("claudeAgent")]: "#d97757",
  [ProviderDriverKind.make("antigravity")]: "#5b87bf",
};

/** The logo's own color, or null for logos that swap between black and white per theme. */
export function providerLogoColor(driverKind: ProviderDriverKind): string | null {
  const fill = providerClients.get(driverKind)?.icon?.fill;
  if (fill) return fill.light === fill.dark ? fill.light : null;
  return BUNDLED_LOGO_COLOR_BY_PROVIDER[driverKind] ?? null;
}

export function providerTextColor(driverKind: ProviderDriverKind): {
  readonly className?: string;
  readonly style?: CSSProperties;
} {
  const icon = providerClients.get(driverKind)?.icon;
  if (icon) {
    return {
      className: "text-(--icon-light) dark:text-(--icon-dark)",
      style: { "--icon-light": icon.fill.light, "--icon-dark": icon.fill.dark } as CSSProperties,
    };
  }
  const className = PROVIDER_TEXT_COLOR_BY_PROVIDER[driverKind];
  return className ? { className } : {};
}

export function resolveProviderInstanceAcpRegistryIconUrl(input: {
  readonly driverKind: ProviderDriverKind;
  readonly agentId?: string | undefined;
  readonly iconUrl?: string | undefined;
}): string | null {
  if (input.driverKind !== "acpRegistry") return null;
  return (
    resolveOfficialAcpRegistryIconUrl(input.iconUrl ?? null) ??
    officialAcpRegistryIconUrlForAgentId(input.agentId?.trim() || null)
  );
}

export const ProviderInstanceIcon = memo(function ProviderInstanceIcon(props: {
  driverKind: ProviderDriverKind;
  displayName: string;
  accentColor?: string | undefined;
  acpRegistryAgentId?: string | undefined;
  acpRegistryIconUrl?: string | undefined;
  showBadge?: boolean;
  badgeContent?: "initials" | "none";
  size?: "default" | "compact";
  className?: string;
  iconClassName?: string;
  badgeClassName?: string;
  indicatorBackground?: string;
  hideHanzoWordmark?: boolean;
}) {
  const isZooLabs = props.driverKind === "zoo" || /^zoo\b/i.test(props.displayName);
  const isQwenLocal =
    props.driverKind === "qwen" ||
    ((props.driverKind === "local" || props.driverKind === "hanzo-local") &&
      /qwen/i.test(props.displayName));
  const isHanzoCloud =
    (props.driverKind === "hanzo" &&
      (props.displayName === "Hanzo Cloud" || props.hideHanzoWordmark === true)) ||
    (props.driverKind === "hanzoGen" && props.hideHanzoWordmark === true);
  const isLocalHanzoNode =
    props.driverKind === "local" ||
    props.driverKind === "hanzo-local" ||
    /local\s+(zen|device|node|private)|devices\s*·\s*local|hanzo\s+engine/i.test(props.displayName);
  const Icon = isZooLabs
    ? ZooIcon
    : isQwenLocal
      ? QwenIcon
      : isLocalHanzoNode
        ? (LaptopIcon as unknown as Icon)
        : isHanzoCloud
          ? (CloudIcon as unknown as Icon)
          : (PROVIDER_ICON_BY_PROVIDER[props.driverKind] ?? null);
  const packageIcon =
    isZooLabs || isQwenLocal || isLocalHanzoNode || isHanzoCloud
      ? undefined
      : providerClients.get(props.driverKind)?.icon;
  const indicatorBackground = props.indicatorBackground ?? "var(--card)";
  const accentColor = normalizeProviderAccentColor(props.accentColor);
  const accentStyle = accentColor
    ? ({
        "--provider-accent": accentColor,
        "--provider-accent-foreground": providerAccentForegroundColor(accentColor),
      } as CSSProperties)
    : undefined;
  const badgeContent = props.badgeContent ?? "initials";
  const iconClassName = cn(props.size === "compact" && "size-3.5", props.iconClassName);
  const isAcpRegistry = props.driverKind === "acpRegistry";
  // A custom OpenAI-compatible endpoint has no brand: show its name, marked with the protocol.
  const isCustomEndpoint = props.driverKind === "openaiCompatible";
  const acpRegistryIconUrl = resolveProviderInstanceAcpRegistryIconUrl({
    driverKind: props.driverKind,
    agentId: props.acpRegistryAgentId,
    iconUrl: props.acpRegistryIconUrl,
  });

  return (
    <span
      className={cn(
        "relative isolate z-30 inline-flex shrink-0 items-center justify-center overflow-visible",
        props.className,
      )}
      style={accentStyle}
      data-provider-accent-color={accentColor}
    >
      {isAcpRegistry ? (
        <AcpRegistryAgentIcon
          className={cn("size-5 rounded-none bg-transparent", iconClassName)}
          fallbackClassName="size-full"
          icon={acpRegistryIconUrl}
        />
      ) : isCustomEndpoint ? (
        // The tile is a size container: below ~18px it keeps one letter and drops the mark.
        <span
          className={cn(
            "@container relative flex size-5 shrink-0 items-center justify-center rounded-md border bg-card text-4xs font-semibold leading-none text-foreground",
            iconClassName,
          )}
          aria-hidden
        >
          {Array.from(providerInstanceInitials(props.displayName))[0]}
          <span className="@max-[1.1rem]:hidden">
            {Array.from(providerInstanceInitials(props.displayName)).slice(1).join("")}
          </span>
          <span
            className={cn(
              "pointer-events-none absolute right-[-0.3125rem] bottom-[-0.3125rem] z-10 flex size-3 items-center justify-center rounded-full border bg-card text-foreground shadow-sm @max-[1.1rem]:hidden",
              props.badgeClassName,
            )}
            style={{ borderColor: indicatorBackground }}
          >
            <OpenAI className="size-2" />
          </span>
        </span>
      ) : packageIcon ? (
        <ProviderPackageIcon
          icon={packageIcon}
          className={cn("size-5 shrink-0", iconClassName)}
          aria-hidden
        />
      ) : Icon ? (
        <Icon className={cn("size-5 shrink-0", iconClassName)} aria-hidden />
      ) : (
        <span className={cn("text-3xs font-semibold leading-none", iconClassName)}>
          {providerInstanceInitials(props.displayName)}
        </span>
      )}
      {isCustomEndpoint ? null : props.showBadge ? (
        <span
          className={cn(
            "pointer-events-none absolute right-0 bottom-0 z-10 flex h-3.5 min-w-3.5 items-center justify-center rounded-full border px-0.5 text-4xs font-semibold leading-none shadow-sm",
            accentColor
              ? "bg-(--provider-accent) text-(--provider-accent-foreground)"
              : "bg-card text-muted-foreground",
            props.size === "compact" &&
              "right-[-0.1875rem] bottom-[-0.1875rem] h-3 min-w-3 px-0.5 text-5xs",
            props.badgeClassName,
          )}
          style={{ borderColor: indicatorBackground }}
          aria-hidden
        >
          {badgeContent === "initials" ? providerInstanceInitials(props.displayName) : null}
        </span>
      ) : null}
    </span>
  );
});
