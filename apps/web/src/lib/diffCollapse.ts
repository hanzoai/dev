import type { FileDiffMetadata } from "@pierre/diffs";

export const LARGE_DIFF_FILE_LINE_THRESHOLD = 400;

export function getDiffFileChangedLineCount(
  fileDiff: Pick<FileDiffMetadata, "hunks" | "unifiedLineCount">,
  stat?: { readonly additions: number; readonly deletions: number } | null,
): number {
  if (stat) {
    return stat.additions + stat.deletions;
  }
  let changed = 0;
  for (const hunk of fileDiff.hunks) {
    changed += hunk.additionLines + hunk.deletionLines;
  }
  return changed > 0 ? changed : fileDiff.unifiedLineCount;
}

export function isLargeDiffFile(
  fileDiff: Pick<FileDiffMetadata, "hunks" | "unifiedLineCount">,
  stat?: { readonly additions: number; readonly deletions: number } | null,
): boolean {
  return getDiffFileChangedLineCount(fileDiff, stat) >= LARGE_DIFF_FILE_LINE_THRESHOLD;
}

export function resolveDefaultCollapsedDiffFileKeys(input: {
  readonly entries: ReadonlyArray<{
    readonly fileKey: string;
    readonly fileDiff: FileDiffMetadata;
  }>;
  readonly diffFilesCollapsed: boolean;
  readonly fileStats?: ReadonlyMap<
    string,
    { readonly additions: number; readonly deletions: number }
  >;
  readonly selectedFilePath?: string | null;
  readonly resolvePath: (fileDiff: FileDiffMetadata) => string;
}): ReadonlySet<string> {
  if (input.diffFilesCollapsed) {
    return new Set(input.entries.map((entry) => entry.fileKey));
  }
  const collapsed = new Set<string>();
  for (const entry of input.entries) {
    const filePath = input.resolvePath(entry.fileDiff);
    if (input.selectedFilePath && filePath === input.selectedFilePath) {
      continue;
    }
    const stat = input.fileStats?.get(filePath);
    if (isLargeDiffFile(entry.fileDiff, stat)) {
      collapsed.add(entry.fileKey);
    }
  }
  return collapsed;
}

export function areAllDiffFilesCollapsed(
  fileKeys: ReadonlyArray<string>,
  collapsedFileKeys: ReadonlySet<string>,
): boolean {
  return fileKeys.length > 0 && fileKeys.every((fileKey) => collapsedFileKeys.has(fileKey));
}

export function toggleAllDiffFiles(
  fileKeys: ReadonlyArray<string>,
  collapsedFileKeys: ReadonlySet<string>,
): ReadonlySet<string> {
  return areAllDiffFilesCollapsed(fileKeys, collapsedFileKeys) ? new Set() : new Set(fileKeys);
}
