import { parsePatchFiles } from "@pierre/diffs/utils/parsePatchFiles";
import { describe, expect, it } from "vite-plus/test";

import {
  areAllDiffFilesCollapsed,
  getDiffFileChangedLineCount,
  isLargeDiffFile,
  LARGE_DIFF_FILE_LINE_THRESHOLD,
  resolveDefaultCollapsedDiffFileKeys,
  toggleAllDiffFiles,
} from "./diffCollapse";
import { buildFileDiffEntries, formatFileDiffPatch, resolveFileDiffPath } from "./diffRendering";

function makePatch(fileName: string, addedLines: number): string {
  const body = Array.from({ length: addedLines }, (_, index) => `+line ${index + 1}`).join("\n");
  return `diff --git a/${fileName} b/${fileName}\nnew file mode 100644\n--- /dev/null\n+++ b/${fileName}\n@@ -0,0 +1,${addedLines} @@\n${body}\n`;
}

describe("diffCollapse large-file auto-collapse", () => {
  it("auto-collapses files at or above the threshold while keeping small files expanded", () => {
    const patch = `${makePatch("small.ts", 10)}${makePatch("large.ts", LARGE_DIFF_FILE_LINE_THRESHOLD)}`;
    const files = parsePatchFiles(patch, { cacheKeyPrefix: "test" }).flatMap((p) => p.files);
    const entries = buildFileDiffEntries(files);

    expect(getDiffFileChangedLineCount(entries[0]!.fileDiff)).toBe(10);
    expect(getDiffFileChangedLineCount(entries[1]!.fileDiff)).toBe(LARGE_DIFF_FILE_LINE_THRESHOLD);
    expect(isLargeDiffFile(entries[0]!.fileDiff)).toBe(false);
    expect(isLargeDiffFile(entries[1]!.fileDiff)).toBe(true);

    const collapsed = resolveDefaultCollapsedDiffFileKeys({
      entries,
      diffFilesCollapsed: false,
      resolvePath: resolveFileDiffPath,
    });
    expect(collapsed.has(entries[0]!.fileKey)).toBe(false);
    expect(collapsed.has(entries[1]!.fileKey)).toBe(true);
  });

  it("keeps an explicitly selected large file expanded", () => {
    const patch = makePatch("huge.ts", LARGE_DIFF_FILE_LINE_THRESHOLD + 20);
    const files = parsePatchFiles(patch, { cacheKeyPrefix: "test" }).flatMap((p) => p.files);
    const entries = buildFileDiffEntries(files);

    const collapsed = resolveDefaultCollapsedDiffFileKeys({
      entries,
      diffFilesCollapsed: false,
      selectedFilePath: "huge.ts",
      resolvePath: resolveFileDiffPath,
    });
    expect(collapsed.size).toBe(0);
  });

  it("uses deferred fileStats when hunks are not loaded yet", () => {
    const files = parsePatchFiles(makePatch("lazy.ts", 1), { cacheKeyPrefix: "test" }).flatMap(
      (p) => p.files,
    );
    const pending = { ...files[0]!, hunks: [], unifiedLineCount: 0 };
    const entries = buildFileDiffEntries([pending]);

    const collapsed = resolveDefaultCollapsedDiffFileKeys({
      entries,
      diffFilesCollapsed: false,
      fileStats: new Map([["lazy.ts", { additions: 300, deletions: 150 }]]),
      resolvePath: resolveFileDiffPath,
    });
    expect(collapsed.has(entries[0]!.fileKey)).toBe(true);
    expect(areAllDiffFilesCollapsed([entries[0]!.fileKey], collapsed)).toBe(true);
    expect(toggleAllDiffFiles([entries[0]!.fileKey], collapsed).size).toBe(0);
  });
});

describe("formatFileDiffPatch", () => {
  it("reconstructs a unified diff patch for modified and new files", () => {
    const raw =
      "diff --git a/src/app.ts b/src/app.ts\n--- a/src/app.ts\n+++ b/src/app.ts\n@@ -1,3 +1,3 @@\n keep\n-before\n+after\n end\n";
    const fileDiff = parsePatchFiles(raw, { cacheKeyPrefix: "fmt" })[0]!.files[0]!;
    const formatted = formatFileDiffPatch(fileDiff);

    expect(formatted).toContain("diff --git a/src/app.ts b/src/app.ts");
    expect(formatted).toContain("--- a/src/app.ts");
    expect(formatted).toContain("+++ b/src/app.ts");
    expect(formatted).toContain(" keep");
    expect(formatted).toContain("-before");
    expect(formatted).toContain("+after");
    expect(formatted).toContain(" end");
  });

  it("returns null when a file diff has no hunks", () => {
    const fileDiff = parsePatchFiles(makePatch("empty.ts", 1), { cacheKeyPrefix: "fmt" })[0]!
      .files[0]!;
    expect(formatFileDiffPatch({ ...fileDiff, hunks: [] })).toBeNull();
  });
});
