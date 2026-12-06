import {
  threadRuntimeCanArchive,
  type ThreadRuntimeSummary,
} from "@hanzo/dev-client-runtime/state/models";

export function threadCanArchive(runtime: ThreadRuntimeSummary | null | undefined): boolean {
  return threadRuntimeCanArchive(runtime);
}
