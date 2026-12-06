import type { PullRequestChangeBreakdown } from "@hanzo/dev-contracts";
import { summarizeChangedFiles } from "@hanzo/dev-shared/changedFileKind";
import type { ProviderFileStats } from "@hanzo/dev-source-control-core/server/PullRequestProvider";

export function toChangeBreakdown(stats: ProviderFileStats): PullRequestChangeBreakdown {
  if (stats.truncated) return null;
  return summarizeChangedFiles(stats.files);
}
