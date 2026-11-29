/** Native Hanzo Platform GitHub App Pull Requests UI for `/dev`. */
import { SizableText, XStack, YStack } from '@hanzo/gui'
import { phrase } from '@hanzo/i18n'
import { useI18n } from '@hanzo/i18n/react'
import {
  AlertCircle,
  Check,
  ChevronDown,
  ChevronRight,
  Clock,
  ExternalLink,
  FileText,
  GitBranch,
  Github,
  GitPullRequest,
  MessageSquare,
  Plus,
  RefreshCw,
  RotateCcw,
  Sparkles,
  X,
} from '@hanzogui/lucide-icons-2'
import { Button, Dialog, DialogContent, DialogDescription, DialogTitle, DropdownMenu, Input, Skeleton, toast } from '@hanzo/ui'
import { useId, useMemo, useState } from 'react'

import { ago } from './ago.ts'
import { Refusal, told } from './api/call.ts'
import {
  branches as listBranches,
  commentGitHubPull,
  createGitHubPull,
  githubPulls,
  githubRepoPull,
  githubRepoPulls,
  mergeGitHubPull,
  parseGitHubRepo,
  updateGitHubPull,
  type Branch,
  type Branches,
  type GitHubPull,
  type GitHubPullComment,
  type GitHubPullDetail,
  type GitHubPullList,
  type GitHubPullMergeMethod,
  type GitHubPullMergeResult,
} from './api/github.ts'
import { pinHub } from './choice.ts'
import { useRead } from './data.ts'
import { useHost, useTarget } from './host.tsx'
import { matches } from './merge.ts'
import { Out } from './out.tsx'
import { RING, RING_INSET } from './pane.ts'

export const EMPTY_GITHUB_PULLS: GitHubPullList = { pulls: [], connected: false, total: 0 }
const EMPTY_BRANCHES: Branches = { branches: [], next: '', total: 0 }

const MERGE_METHODS: ReadonlyArray<{ id: GitHubPullMergeMethod; label: string }> = [
  { id: 'squash', label: phrase('Squash and merge') },
  { id: 'merge', label: phrase('Create a merge commit') },
  { id: 'rebase', label: phrase('Rebase and merge') },
]

/** Build the Dev session prompt for reviewing a GitHub pull request. */
export function reviewPullPrompt(
  pr: Pick<GitHubPull, 'number' | 'repo' | 'title' | 'head' | 'headRepo' | 'base' | 'url'>,
): string {
  const from = formatHeadRef(pr)
  const lines = [
    `Review GitHub PR #${pr.number} on ${pr.repo}: ${pr.title}`,
    from && pr.base ? `Branch: ${from} → ${pr.base}` : '',
    pr.url || '',
    '',
    'Inspect the diff, run the tests and typecheck, check for edge cases or regressions, and summarize whether this PR is ready to merge or needs changes.',
  ]
  return lines
    .filter((line, idx, arr) => line !== '' || (idx > 0 && arr[idx - 1] !== ''))
    .join('\n')
    .trim()
}

function formatHeadRef(pr: Pick<GitHubPull, 'repo' | 'head' | 'headRepo'>): string {
  if (!pr.head) return ''
  if (pr.headRepo && pr.headRepo.toLowerCase() !== pr.repo.toLowerCase()) {
    return `${pr.headRepo}:${pr.head}`
  }
  return pr.head
}

function pullKey(pr: Pick<GitHubPull, 'repo' | 'number'>): string {
  return `${pr.repo.toLowerCase()}#${pr.number}`
}

function isConflictError(err: unknown): boolean {
  if (err instanceof Refusal) return err.status === 409
  if (err && typeof err === 'object' && 'status' in err) {
    return (err as { status?: unknown }).status === 409
  }
  return false
}

function Pill({
  children,
  tone = 'soft',
  dataSlot,
}: {
  children: string
  tone?: 'soft' | 'ink' | 'success' | 'danger'
  dataSlot?: string
}) {
  const color = tone === 'success' ? '$green10' : tone === 'danger' ? '$red10' : tone === 'ink' ? '$ink' : '$soft'
  return (
    <XStack
      data-slot={dataSlot}
      px="$2"
      py={1}
      rounded={999}
      borderWidth={1}
      borderColor="$borderColor"
      bg="$panel"
      shrink={0}
    >
      <SizableText size="$1" color={color} fontWeight={tone === 'ink' ? '500' : '400'} numberOfLines={1}>
        {children}
      </SizableText>
    </XStack>
  )
}

export function visiblePulls(
  pulls: readonly GitHubPull[],
  overrides: Readonly<Record<string, GitHubPull>>,
  stateFilter: 'open' | 'closed' | 'all',
  repoFilter = '',
  search = '',
  scoped = false,
): GitHubPull[] {
  const byKey = new Map<string, GitHubPull>()
  for (const pr of pulls) {
    const k = pullKey(pr)
    const override = overrides[k]
    byKey.set(k, override ? { ...pr, ...override } : pr)
  }
  const filterKey = repoFilter.trim().toLowerCase()
  return [...byKey.values()]
    .filter((pr) => {
      if (stateFilter === 'open') return pr.state === 'open'
      if (stateFilter === 'closed') return pr.state === 'closed' || pr.state === 'merged'
      return true
    })
    .filter((pr) => {
      if (!filterKey || scoped) return true
      const repoLower = pr.repo.toLowerCase()
      const bare = repoLower.split('/')[1] ?? ''
      return repoLower === filterKey || bare === filterKey
    })
    .filter((pr) => matches(search, pr.title, `#${pr.number}`, pr.repo, pr.head, pr.base, pr.author))
}

export interface GitHubPullRowProps {
  pr: GitHubPull
  /** Hide repo prefix when already scoped to a single repository. */
  scopedRepo?: boolean
  defaultExpanded?: boolean
  onReview: (pr: GitHubPull) => void
  onMerged: (pr: GitHubPull, result: GitHubPullMergeResult) => void
  onUpdated: (pr: GitHubPull) => void
}

export function GitHubPullRow({
  pr,
  scopedRepo = false,
  defaultExpanded = false,
  onReview,
  onMerged,
  onUpdated,
}: GitHubPullRowProps) {
  const target = useTarget()
  const { t } = useI18n()
  const [expanded, setExpanded] = useState(defaultExpanded)
  const [method, setMethod] = useState<GitHubPullMergeMethod>('squash')
  const [merging, setMerging] = useState(false)
  const [toggling, setToggling] = useState(false)
  const [actionError, setActionError] = useState('')
  const [commentDraft, setCommentDraft] = useState('')
  const [commenting, setCommenting] = useState(false)
  const [postedComments, setPostedComments] = useState<GitHubPullComment[]>([])

  const parsed = parseGitHubRepo(pr.repo)
  const headLabel = formatHeadRef(pr)
  const isOpen = pr.state === 'open'
  const isMerged = pr.state === 'merged'

  const detailRead = useRead<GitHubPullDetail | null>(
    expanded && parsed ? () => githubRepoPull(target, parsed.owner, parsed.name, pr.number) : null,
    null,
    [target, expanded, parsed?.owner, parsed?.name, pr.number],
  )
  const detail = detailRead.value
  const detailLoading = detailRead.loading && !detail
  const detailError = detailRead.error ? told(detailRead.error, t) : ''

  const handleMerge = async () => {
    if (!parsed || merging || !isOpen || pr.draft) return
    setMerging(true)
    setActionError('')
    try {
      const result = await mergeGitHubPull(target, parsed.owner, parsed.name, pr.number, {
        method,
        sha: pr.headSha || undefined,
      })
      if (!result.merged) {
        setActionError(result.message || t('Pull request could not be merged.'))
        return
      }
      toast.success(
        pr.base
          ? t('Merged #{n} into {base}', { n: pr.number, base: pr.base })
          : t('Merged #{n}', { n: pr.number }),
      )
      onMerged(pr, result)
    } catch (e) {
      if (isConflictError(e)) {
        const msg = told(e, t)
        setActionError(
          /conflict/i.test(msg)
            ? msg
            : t('Merge conflict — {reason}', { reason: msg || t('resolve conflicts or update the branch before merging.') }),
        )
      } else {
        setActionError(told(e, t))
      }
    } finally {
      setMerging(false)
    }
  }

  const handleToggleState = async () => {
    if (!parsed || toggling || isMerged) return
    const nextState: 'open' | 'closed' = isOpen ? 'closed' : 'open'
    setToggling(true)
    setActionError('')
    try {
      const updated = await updateGitHubPull(target, parsed.owner, parsed.name, pr.number, { state: nextState })
      toast.success(
        nextState === 'closed'
          ? t('Closed pull request #{n}', { n: pr.number })
          : t('Reopened pull request #{n}', { n: pr.number }),
      )
      onUpdated({ ...pr, ...updated, state: updated.state || nextState })
    } catch (e) {
      setActionError(told(e, t))
    } finally {
      setToggling(false)
    }
  }

  const handleComment = async () => {
    const text = commentDraft.trim()
    if (!parsed || !text || commenting) return
    setCommenting(true)
    setActionError('')
    try {
      const created = await commentGitHubPull(target, parsed.owner, parsed.name, pr.number, text)
      setPostedComments((prev) => [...prev, created])
      setCommentDraft('')
      toast.success(t('Comment posted on #{n}', { n: pr.number }))
    } catch (e) {
      setActionError(told(e, t))
    } finally {
      setCommenting(false)
    }
  }

  const methodLabel = MERGE_METHODS.find((m) => m.id === method)?.label ?? 'Squash and merge'

  return (
    <YStack
      data-slot="github-pr-row"
      data-pr={String(pr.number)}
      data-repo={pr.repo}
      data-state={pr.state}
      borderTopWidth={1}
      borderColor="$borderColor"
    >
      <XStack
        items="center"
        gap="$2"
        px="$3"
        py="$2.5"
        flexWrap="wrap"
        hoverStyle={{ bg: '$hover' }}
      >
        <XStack
          render="button"
          data-slot="pr-expand"
          aria-expanded={expanded}
          aria-label={expanded ? t('Hide details for #{n}', { n: pr.number }) : t('Show details for #{n}', { n: pr.number })}
          onPress={() => setExpanded((v) => !v)}
          flex={1}
          flexBasis={260}
          minW={0}
          items="flex-start"
          gap="$2.5"
          py="$0.5"
          $platform-web={{ textAlign: 'start' }}
          focusVisibleStyle={RING_INSET}
        >
          <XStack pt={2} items="center" gap="$1" shrink={0}>
            {expanded ? <ChevronDown size={13} color="$soft" /> : <ChevronRight size={13} color="$soft" />}
            {isMerged ? (
              <Check size={15} color="$green10" />
            ) : (
              <GitPullRequest size={15} color={isOpen ? '$ink' : '$soft'} />
            )}
          </XStack>
          <YStack flex={1} minW={0} gap="$1" items="flex-start">
            <XStack items="center" gap="$1.5" flexWrap="wrap" maxW="100%">
              <SizableText size="$2" color="$soft" fontVariant={['tabular-nums']} shrink={0}>
                {`#${pr.number}`}
              </SizableText>
              <SizableText size="$3" color="$ink" fontWeight="500" numberOfLines={1} shrink={1}>
                {pr.title || t('Untitled pull request')}
              </SizableText>
              {pr.draft ? <Pill dataSlot="pr-draft-pill">{t('Draft')}</Pill> : null}
              {isMerged ? <Pill tone="success" dataSlot="pr-merged-pill">{t('Merged')}</Pill> : null}
              {pr.state === 'closed' ? <Pill dataSlot="pr-closed-pill">{t('Closed')}</Pill> : null}
            </XStack>
            <SizableText size="$1" color="$soft" numberOfLines={1}>
              {[
                !scopedRepo ? pr.repo : '',
                headLabel && pr.base ? `${headLabel} → ${pr.base}` : headLabel || pr.base,
                pr.author ? `@${pr.author}` : '',
                ago(pr.updatedAt || pr.createdAt),
              ]
                .filter(Boolean)
                .join(' · ')}
            </SizableText>
          </YStack>
        </XStack>

        <XStack items="center" gap="$1.5" flexWrap="wrap" shrink={0}>
          {pr.url && pr.url.startsWith('https://') ? (
            <Out href={pr.url} label={t('Open #{n} on GitHub', { n: pr.number })}>
              <XStack
                width={30}
                height={30}
                items="center"
                justify="center"
                rounded="$2"
                hoverStyle={{ bg: '$raised' }}
              >
                <ExternalLink size={14} color="$soft" />
              </XStack>
            </Out>
          ) : null}
          <Button
            size="sm"
            variant="outline"
            data-slot="pr-review"
            aria-label={t('Review #{n} in Dev', { n: pr.number })}
            onPress={() => onReview(pr)}
          >
            <Sparkles size={13} />
            {t('Review in Dev')}
          </Button>
          {isOpen ? (
            <XStack items="center" gap="$1">
              <Button
                size="sm"
                variant="primary"
                data-slot="pr-merge"
                aria-label={t('Merge #{n}', { n: pr.number })}
                aria-busy={merging}
                disabled={merging || pr.draft || !parsed}
                {...({ title: pr.draft ? t('Draft pull requests must be marked ready before merging') : t(methodLabel) } as object)}
                onPress={() => void handleMerge()}
              >
                {merging ? t('Merging…') : t('Merge')}
              </Button>
              <DropdownMenu
                trigger={
                  <XStack
                    render="button"
                    data-slot="pr-merge-method"
                    aria-label={t('Choose merge method for #{n}', { n: pr.number })}
                    disabled={merging || pr.draft}
                    width={28}
                    height={30}
                    items="center"
                    justify="center"
                    rounded="$2"
                    borderWidth={1}
                    borderColor="$borderColor"
                    bg="$panel"
                    hoverStyle={{ bg: '$hover' }}
                    focusVisibleStyle={RING}
                  >
                    <ChevronDown size={13} color="$soft" />
                  </XStack>
                }
                items={MERGE_METHODS.map((m) => ({
                  key: m.id,
                  label: t(m.label),
                  icon: method === m.id ? <Check size={14} /> : <YStack width={14} />,
                  onSelect: () => setMethod(m.id),
                }))}
              />
            </XStack>
          ) : null}
        </XStack>
      </XStack>

      {actionError ? (
        <XStack data-slot="pr-error" role="alert" items="center" gap="$2" px="$3" pb="$2.5">
          <AlertCircle size={13} color="var(--state-error)" />
          <SizableText size="$1" color="var(--state-error)" flex={1}>
            {actionError}
          </SizableText>
        </XStack>
      ) : null}

      {expanded ? (
        <YStack
          data-slot="pr-details"
          gap="$3"
          px="$4"
          py="$3"
          bg="$panel"
          borderTopWidth={1}
          borderColor="$borderColor"
        >
          {pr.body ? (
            <SizableText size="$2" color="$ink" numberOfLines={6} style={{ whiteSpace: 'pre-wrap' }}>
              {pr.body}
            </SizableText>
          ) : null}

          {detailLoading ? (
            <YStack gap="$2" aria-busy={true}>
              <SizableText size="$1" color="$soft">
                {t('Loading pull request details…')}
              </SizableText>
              <Skeleton layout="block" width="60%" height={12} rounded="$2" />
              <Skeleton layout="block" width="42%" height={12} rounded="$2" />
            </YStack>
          ) : detailError ? (
            <SizableText size="$1" color="var(--state-error)" role="alert">
              {detailError}
            </SizableText>
          ) : detail ? (
            <YStack gap="$2.5">
              <XStack items="center" gap="$2" flexWrap="wrap">
                <SizableText size="$1" color="$soft" fontVariant={['tabular-nums']}>
                  {detail.changedFiles === 1
                    ? t('1 file changed')
                    : t('{n} files changed', { n: detail.changedFiles })}
                </SizableText>
                <SizableText size="$1" color="$green10" fontVariant={['tabular-nums']}>
                  {`+${detail.additions}`}
                </SizableText>
                <SizableText size="$1" color="$red10" fontVariant={['tabular-nums']}>
                  {`−${detail.deletions}`}
                </SizableText>
                {detail.commits > 0 ? (
                  <SizableText size="$1" color="$soft" fontVariant={['tabular-nums']}>
                    {detail.commits === 1 ? t('1 commit') : t('{n} commits', { n: detail.commits })}
                  </SizableText>
                ) : null}
                {detail.state === 'open' ? (
                  detail.mergeable === true ? (
                    <Pill tone="success">{t('Ready to merge')}</Pill>
                  ) : detail.mergeable === false ? (
                    <Pill tone="danger">{t('Merge conflicts')}</Pill>
                  ) : detail.mergeableState ? (
                    <Pill>{detail.mergeableState}</Pill>
                  ) : null
                ) : null}
              </XStack>

              {detail.checks.length > 0 ? (
                <YStack gap="$1.5" data-slot="pr-checks">
                  <SizableText size="$1" color="$soft" fontWeight="500">
                    {t('Checks')}
                  </SizableText>
                  <XStack gap="$1.5" flexWrap="wrap">
                    {detail.checks.map((c) => (
                      <XStack
                        key={c.name}
                        items="center"
                        gap="$1"
                        px="$2"
                        py="$0.5"
                        rounded={999}
                        borderWidth={1}
                        borderColor="$borderColor"
                        bg="$background"
                      >
                        {c.state === 'success' ? (
                          <Check size={11} color="$green10" />
                        ) : c.state === 'failure' ? (
                          <X size={11} color="$red10" />
                        ) : (
                          <Clock size={11} color="$soft" />
                        )}
                        <SizableText size="$1" color="$ink" numberOfLines={1}>
                          {c.name}
                        </SizableText>
                      </XStack>
                    ))}
                  </XStack>
                </YStack>
              ) : null}

              {detail.files.length > 0 ? (
                <YStack gap="$1" data-slot="pr-files">
                  <SizableText size="$1" color="$soft" fontWeight="500">
                    {t('Changed files')}
                  </SizableText>
                  <YStack gap="$0.5">
                    {detail.files.slice(0, 12).map((f) => (
                      <XStack key={f} items="center" gap="$1.5" minW={0}>
                        <FileText size={12} color="$soft" />
                        <SizableText
                          size="$1"
                          color="$ink"
                          numberOfLines={1}
                          style={{ fontFamily: 'var(--f-mono, ui-monospace, monospace)' }}
                        >
                          {f}
                        </SizableText>
                      </XStack>
                    ))}
                    {detail.files.length > 12 ? (
                      <SizableText size="$1" color="$soft">
                        {t('+{n} more files', { n: detail.files.length - 12 })}
                      </SizableText>
                    ) : null}
                  </YStack>
                </YStack>
              ) : null}
            </YStack>
          ) : null}

          {postedComments.length > 0 ? (
            <YStack gap="$1.5" data-slot="pr-posted-comments">
              {postedComments.map((c, idx) => (
                <YStack
                  key={c.id || idx}
                  gap="$0.5"
                  px="$2.5"
                  py="$2"
                  rounded="$2"
                  borderWidth={1}
                  borderColor="$borderColor"
                  bg="$background"
                >
                  <SizableText size="$1" color="$soft">
                    {[c.author ? `@${c.author}` : t('Commented'), ago(c.createdAt)].filter(Boolean).join(' · ')}
                  </SizableText>
                  <SizableText size="$2" color="$ink">
                    {c.body}
                  </SizableText>
                </YStack>
              ))}
            </YStack>
          ) : null}

          <XStack gap="$2" items="center" flexWrap="wrap">
            <YStack flex={1} minW={180}>
              <Input
                value={commentDraft}
                onChangeText={setCommentDraft}
                placeholder={t('Add a comment on GitHub…')}
                aria-label={t('Comment on #{n}', { n: pr.number })}
                disabled={commenting}
                onKeyDown={(e: { key?: string }) => {
                  if (e.key === 'Enter' && commentDraft.trim()) void handleComment()
                }}
              />
            </YStack>
            <Button
              size="sm"
              variant="outline"
              data-slot="pr-comment-submit"
              disabled={commenting || !commentDraft.trim()}
              onPress={() => void handleComment()}
            >
              <MessageSquare size={13} />
              {commenting ? t('Posting…') : t('Comment')}
            </Button>
            {!isMerged ? (
              <Button
                size="sm"
                variant="outline"
                data-slot="pr-toggle-state"
                disabled={toggling}
                onPress={() => void handleToggleState()}
              >
                {isOpen ? <X size={13} /> : <RotateCcw size={13} />}
                {toggling
                  ? isOpen
                    ? t('Closing…')
                    : t('Reopening…')
                  : isOpen
                    ? t('Close PR')
                    : t('Reopen PR')}
              </Button>
            ) : null}
          </XStack>
        </YStack>
      ) : null}
    </YStack>
  )
}

export interface CreateGitHubPullDialogProps {
  open: boolean
  onOpenChange: (open: boolean) => void
  /** `owner/name` repository on GitHub. */
  repo: string
  defaultBase?: string
  onCreated?: (pr: GitHubPull) => void
}

export function CreateGitHubPullDialog({
  open,
  onOpenChange,
  repo,
  defaultBase = 'main',
  onCreated,
}: CreateGitHubPullDialogProps) {
  const target = useTarget()
  const { t } = useI18n()
  const id = useId()
  const parsed = parseGitHubRepo(repo)
  const branchRead = useRead(
    open && parsed ? () => listBranches(target, parsed.owner, parsed.name, { limit: 100 }).catch(() => EMPTY_BRANCHES) : null,
    EMPTY_BRANCHES,
    [target, open, parsed?.owner, parsed?.name],
  )
  const branchList: Branch[] = branchRead.value.branches
  const defaultBranch = branchList.find((b) => b.default)?.name || defaultBase || 'main'
  const nonDefaultBranches = useMemo(
    () => branchList.filter((b) => b.name !== defaultBranch),
    [branchList, defaultBranch],
  )

  const [title, setTitle] = useState('')
  const [head, setHead] = useState('')
  const [base, setBase] = useState('')
  const [body, setBody] = useState('')
  const [draft, setDraft] = useState(false)
  const [busy, setBusy] = useState(false)
  const [error, setError] = useState('')

  const effectiveHead = head || nonDefaultBranches[0]?.name || ''
  const effectiveBase = base || defaultBranch

  const handleOpenChange = (next: boolean) => {
    if (!next) setError('')
    onOpenChange(next)
  }

  const submit = async () => {
    if (!parsed || busy) return
    if (!title.trim()) {
      setError(t('Enter a pull request title.'))
      return
    }
    if (!effectiveHead.trim()) {
      setError(t('Choose a head branch.'))
      return
    }
    setBusy(true)
    setError('')
    try {
      const created = await createGitHubPull(target, parsed.owner, parsed.name, {
        title: title.trim(),
        head: effectiveHead.trim(),
        base: effectiveBase.trim() || defaultBranch,
        body: body.trim() || undefined,
        draft,
      })
      toast.success(t('Opened pull request #{n}', { n: created.number }))
      setTitle('')
      setBody('')
      setDraft(false)
      onCreated?.(created)
      onOpenChange(false)
    } catch (e) {
      setError(told(e, t))
    } finally {
      setBusy(false)
    }
  }

  return (
    <Dialog open={open} onOpenChange={handleOpenChange}>
      <DialogContent maxW={520} gap="$3" data-slot="create-github-pr-dialog">
        <DialogTitle>{t('Open pull request')}</DialogTitle>
        <DialogDescription>
          {t('Open a GitHub pull request on {repo} via the Hanzo GitHub App.', { repo })}
        </DialogDescription>

        <YStack gap="$2.5">
          <YStack gap="$1">
            <SizableText render="label" size="$2" color="$soft" htmlFor={`${id}-title`}>
              {t('Title')}
            </SizableText>
            <Input
              id={`${id}-title`}
              value={title}
              onChangeText={setTitle}
              placeholder={t('Short summary of changes')}
              aria-label={t('Pull request title')}
              disabled={busy}
            />
          </YStack>

          <XStack gap="$2" flexWrap="wrap">
            <YStack flex={1} minW={160} gap="$1">
              <SizableText render="label" size="$2" color="$soft" htmlFor={`${id}-head`}>
                {t('Head branch')}
              </SizableText>
              <Input
                id={`${id}-head`}
                value={effectiveHead}
                onChangeText={setHead}
                placeholder="feature/my-change"
                aria-label={t('Head branch')}
                disabled={busy}
              />
            </YStack>
            <YStack flex={1} minW={140} gap="$1">
              <SizableText render="label" size="$2" color="$soft" htmlFor={`${id}-base`}>
                {t('Base branch')}
              </SizableText>
              <Input
                id={`${id}-base`}
                value={effectiveBase}
                onChangeText={setBase}
                placeholder={defaultBranch}
                aria-label={t('Base branch')}
                disabled={busy}
              />
            </YStack>
          </XStack>

          {nonDefaultBranches.length > 0 ? (
            <XStack gap="$1.5" flexWrap="wrap" items="center">
              <SizableText size="$1" color="$soft">
                {t('Branches:')}
              </SizableText>
              {nonDefaultBranches.slice(0, 8).map((b) => {
                const selected = effectiveHead === b.name
                return (
                  <XStack
                    key={b.name}
                    render="button"
                    aria-pressed={selected}
                    onPress={() => setHead(b.name)}
                    items="center"
                    gap="$1"
                    px="$2"
                    py="$0.5"
                    rounded={999}
                    borderWidth={1}
                    borderColor={selected ? '$ink' : '$borderColor'}
                    bg={selected ? '$ink' : '$panel'}
                    focusVisibleStyle={RING}
                  >
                    <GitBranch size={11} color={selected ? '$background' : '$soft'} />
                    <SizableText size="$1" color={selected ? '$background' : '$ink'} numberOfLines={1}>
                      {b.name}
                    </SizableText>
                  </XStack>
                )
              })}
            </XStack>
          ) : null}

          <YStack gap="$1">
            <SizableText render="label" size="$2" color="$soft" htmlFor={`${id}-body`}>
              {t('Description')}
            </SizableText>
            <Input
              id={`${id}-body`}
              value={body}
              onChangeText={setBody}
              placeholder={t('Optional details, test plan, or context')}
              aria-label={t('Pull request description')}
              disabled={busy}
            />
          </YStack>

          <XStack items="center" gap="$2">
            <XStack
              render="button"
              role="checkbox"
              aria-checked={draft}
              aria-label={t('Open as draft')}
              onPress={() => setDraft((v) => !v)}
              items="center"
              gap="$1.5"
              px="$2.5"
              py="$1"
              rounded="$2"
              borderWidth={1}
              borderColor={draft ? '$ink' : '$borderColor'}
              bg={draft ? '$hover' : '$panel'}
              focusVisibleStyle={RING}
            >
              {draft ? <Check size={12} color="$ink" /> : <YStack width={12} height={12} />}
              <SizableText size="$2" color="$ink">
                {t('Draft pull request')}
              </SizableText>
            </XStack>
          </XStack>

          {error ? (
            <SizableText size="$2" color="var(--state-error)" role="alert">
              {error}
            </SizableText>
          ) : null}

          <XStack justify="flex-end" gap="$2">
            <Button size="sm" variant="outline" disabled={busy} onPress={() => handleOpenChange(false)}>
              {t('Cancel')}
            </Button>
            <Button
              size="sm"
              variant="primary"
              data-slot="create-github-pr-submit"
              disabled={busy || !title.trim() || !effectiveHead.trim()}
              onPress={() => void submit()}
            >
              <GitPullRequest size={14} />
              {busy ? t('Opening…') : t('Open pull request')}
            </Button>
          </XStack>
        </YStack>
      </DialogContent>
    </Dialog>
  )
}

export interface GitHubPullsListProps {
  /** Exact `owner/name` repository to scope queries to. */
  repo?: string
  /** Optional board/project filter when showing org-wide PRs (matches `owner/name` or bare `name`). */
  repoFilter?: string
  /** Initial state filter (`open` by default). */
  initialState?: 'open' | 'closed' | 'all'
  /** Optional external search filter. */
  search?: string
  /** Optional pre-supplied PR list (skips network fetch when provided). */
  pulls?: GitHubPull[]
  /** Show the Open PR button when `repo` is set. */
  allowCreate?: boolean
  /** Default base branch when opening a PR on `repo`. */
  defaultBase?: string
  /** Triggered when clicking "Review in Dev". */
  onReview?: (pr: GitHubPull) => void
  /** Triggered after merge, close/reopen, or PR creation so parent badges refresh. */
  onChanged?: () => void
  /** Compact header styling for dialogs / side panels. */
  compact?: boolean
}

export function GitHubPullsList({
  repo = '',
  repoFilter = '',
  initialState = 'open',
  search = '',
  pulls: provided,
  allowCreate = false,
  defaultBase = 'main',
  onReview,
  onChanged,
  compact = false,
}: GitHubPullsListProps) {
  const host = useHost()
  const target = useTarget()
  const { t } = useI18n()
  const signed = Boolean(host.person)
  const [stateFilter, setStateFilter] = useState<'open' | 'closed' | 'all'>(initialState)
  const [overrides, setOverrides] = useState<Record<string, GitHubPull>>({})
  const [createdList, setCreatedList] = useState<GitHubPull[]>([])
  const [notice, setNotice] = useState('')
  const [creating, setCreating] = useState(false)

  const parsed = repo ? parseGitHubRepo(repo) : null
  const shouldRead = signed && provided === undefined
  const read = useRead<GitHubPullList>(
    shouldRead
      ? () =>
          parsed
            ? githubRepoPulls(target, parsed.owner, parsed.name, { state: stateFilter, limit: 50 })
            : githubPulls(target, { repo: repoFilter.includes('/') ? repoFilter : undefined, state: stateFilter, limit: 50 })
      : null,
    EMPTY_GITHUB_PULLS,
    [target, shouldRead, parsed?.owner, parsed?.name, repoFilter, stateFilter],
  )

  const rawRows = provided ?? read.value.pulls
  const mergedRows = useMemo(
    () => visiblePulls([...createdList, ...rawRows], overrides, stateFilter, repoFilter, search, Boolean(parsed)),
    [createdList, rawRows, overrides, stateFilter, repoFilter, parsed, search],
  )

  const startReview = (pr: GitHubPull) => {
    if (onReview) {
      onReview(pr)
      return
    }
    const at = parseGitHubRepo(pr.repo)
    if (at) {
      pinHub(
        host.org,
        { owner: at.owner, name: at.name, private: false, branch: pr.base || 'main' },
        reviewPullPrompt(pr),
      )
    }
    host.go('')
  }

  const handleMerged = (pr: GitHubPull, result: GitHubPullMergeResult) => {
    const next: GitHubPull = {
      ...pr,
      state: 'merged',
      mergedAt: new Date().toISOString(),
    }
    setOverrides((prev) => ({ ...prev, [pullKey(pr)]: next }))
    setNotice(
      result.message ||
        (pr.base
          ? t('Merged #{n} into {base}', { n: pr.number, base: pr.base })
          : t('Merged #{n}', { n: pr.number })),
    )
    read.reload()
    onChanged?.()
  }

  const handleUpdated = (pr: GitHubPull) => {
    setOverrides((prev) => ({ ...prev, [pullKey(pr)]: pr }))
    read.reload()
    onChanged?.()
  }

  const handleCreated = (pr: GitHubPull) => {
    setCreatedList((prev) => [pr, ...prev])
    read.reload()
    onChanged?.()
  }

  return (
    <YStack data-slot="github-pulls-list" gap="$2.5" minW={0} width="100%">
      {notice ? (
        <XStack
          data-slot="pr-merge-notice"
          role="status"
          items="center"
          justify="space-between"
          gap="$2"
          px="$3"
          py="$2"
          rounded="$3"
          borderWidth={1}
          borderColor="$borderColor"
          bg="$panel"
        >
          <XStack items="center" gap="$1.5" flex={1} minW={0}>
            <Check size={14} color="$green10" />
            <SizableText size="$2" color="$ink" numberOfLines={2}>
              {notice}
            </SizableText>
          </XStack>
          <XStack
            render="button"
            aria-label={t('Dismiss notice')}
            onPress={() => setNotice('')}
            p="$1"
            rounded="$2"
            hoverStyle={{ bg: '$hover' }}
          >
            <X size={13} color="$soft" />
          </XStack>
        </XStack>
      ) : null}

      <YStack borderWidth={1} borderColor="$borderColor" rounded="$3" overflow="hidden">
        <XStack
          px="$3"
          py="$2"
          gap="$2"
          items="center"
          justify="space-between"
          bg="$panel"
          flexWrap="wrap"
        >
          <XStack items="center" gap="$2.5" flexWrap="wrap">
            {(
              [
                ['open', t('Open')],
                ['closed', t('Closed')],
                ['all', t('All')],
              ] as const
            ).map(([val, label]) => {
              const active = stateFilter === val
              return (
                <XStack
                  key={val}
                  render="button"
                  data-slot={`pr-filter-${val}`}
                  aria-pressed={active}
                  aria-label={t('{state} pull requests', { state: label })}
                  onPress={() => setStateFilter(val)}
                  items="center"
                  gap="$1"
                  px="$2"
                  py="$1"
                  rounded="$2"
                  bg={active ? '$hover' : 'transparent'}
                  focusVisibleStyle={RING}
                >
                  <SizableText size="$2" color={active ? '$ink' : '$soft'} fontWeight={active ? '500' : '400'}>
                    {label}
                  </SizableText>
                </XStack>
              )
            })}
            <SizableText size="$1" color="$soft" fontVariant={['tabular-nums']}>
              {mergedRows.length === 1 ? t('1 pull request') : t('{n} pull requests', { n: mergedRows.length })}
            </SizableText>
          </XStack>

          <XStack items="center" gap="$1.5">
            {allowCreate && parsed ? (
              <Button
                size="sm"
                variant="outline"
                data-slot="pr-open-new"
                onPress={() => setCreating(true)}
              >
                <Plus size={13} />
                {t('Open PR')}
              </Button>
            ) : null}
            {shouldRead ? (
              <XStack
                render="button"
                aria-label={t('Refresh pull requests')}
                onPress={read.reload}
                width={30}
                height={30}
                items="center"
                justify="center"
                rounded="$2"
                hoverStyle={{ bg: '$hover' }}
                focusVisibleStyle={RING}
              >
                <RefreshCw size={13} color="$soft" />
              </XStack>
            ) : null}
          </XStack>
        </XStack>

        {read.error ? (
          <YStack px="$4" py="$6" gap="$2.5" items="center" borderTopWidth={1} borderColor="$borderColor">
            <SizableText size="$2" color="var(--state-error)" text="center">
              {told(read.error, t)}
            </SizableText>
            <Button size="sm" variant="outline" onPress={read.reload}>
              {t('Try again')}
            </Button>
          </YStack>
        ) : read.loading && mergedRows.length === 0 ? (
          <YStack gap="$2" px="$3" py="$4" borderTopWidth={1} borderColor="$borderColor" aria-busy={true}>
            <SizableText size="$2" color="$soft">
              {t('Loading GitHub pull requests…')}
            </SizableText>
            <Skeleton layout="block" width="52%" height={14} rounded="$2" />
            <Skeleton layout="block" width="38%" height={12} rounded="$2" />
          </YStack>
        ) : mergedRows.length === 0 ? (
          <YStack
            px="$4"
            py={compact ? '$5' : '$7'}
            gap="$2"
            items="center"
            borderTopWidth={1}
            borderColor="$borderColor"
          >
            <Github size={16} color="$soft" />
            <SizableText size="$2" color="$soft" text="center">
              {stateFilter === 'open'
                ? t('No open GitHub pull requests.')
                : stateFilter === 'closed'
                  ? t('No closed GitHub pull requests.')
                  : t('No GitHub pull requests found.')}
            </SizableText>
          </YStack>
        ) : (
          mergedRows.map((pr) => (
            <GitHubPullRow
              key={pullKey(pr)}
              pr={pr}
              scopedRepo={Boolean(parsed)}
              onReview={startReview}
              onMerged={handleMerged}
              onUpdated={handleUpdated}
            />
          ))
        )}
      </YStack>

      {parsed ? (
        <CreateGitHubPullDialog
          open={creating}
          onOpenChange={setCreating}
          repo={`${parsed.owner}/${parsed.name}`}
          defaultBase={defaultBase}
          onCreated={handleCreated}
        />
      ) : null}
    </YStack>
  )
}

export interface GitHubPullsPillProps {
  /** `owner/name` repository on GitHub. */
  repo: string
  defaultBase?: string
  allowCreate?: boolean
  /** Keep the pill visible even when 0 PRs are open (useful in Project workspace header). */
  alwaysShow?: boolean
  /** Optional custom handler when clicking "Review in Dev" from inside the popover. */
  onReview?: (pr: GitHubPull) => void
}

/**
 * Compact header pill (`N PRs`) for Project workspaces and active Dev sessions.
 * Clicking opens a clean modal drawer with live PR inspection, commenting,
 * closing/reopening, creating, Review in Dev, and 1-click Merge.
 */
export function GitHubPullsPill({
  repo,
  defaultBase = 'main',
  allowCreate = true,
  alwaysShow = false,
  onReview,
}: GitHubPullsPillProps) {
  const host = useHost()
  const target = useTarget()
  const { t } = useI18n()
  const signed = Boolean(host.person)
  const parsed = parseGitHubRepo(repo)
  const [open, setOpen] = useState(false)

  const read = useRead<GitHubPullList>(
    signed && parsed
      ? () => githubRepoPulls(target, parsed.owner, parsed.name, { state: 'open', limit: 30 })
      : null,
    EMPTY_GITHUB_PULLS,
    [target, signed, parsed?.owner, parsed?.name],
  )

  if (!signed || !parsed) return null
  const openCount = read.value.pulls.length
  if (!alwaysShow && openCount === 0) return null

  const fullName = `${parsed.owner}/${parsed.name}`
  const label = openCount === 1 ? t('1 PR') : openCount > 1 ? t('{n} PRs', { n: openCount }) : t('PRs')

  return (
    <>
      <XStack
        render="button"
        data-slot="github-pulls-pill"
        data-repo={fullName}
        data-count={String(openCount)}
        aria-label={t('GitHub pull requests for {repo} ({n} open)', { repo: fullName, n: openCount })}
        {...({ title: t('GitHub pull requests for {repo}', { repo: fullName }) } as object)}
        onPress={() => setOpen(true)}
        items="center"
        gap="$1.5"
        px="$2"
        py="$0.5"
        minH={26}
        rounded={999}
        borderWidth={1}
        borderColor="$borderColor"
        bg="$panel"
        shrink={0}
        hoverStyle={{ bg: '$hover' }}
        focusVisibleStyle={RING}
      >
        <GitPullRequest size={12} color="$ink" aria-hidden />
        <SizableText size="$1" color="$ink" fontWeight="500" fontVariant={['tabular-nums']} numberOfLines={1}>
          {label}
        </SizableText>
      </XStack>

      <Dialog open={open} onOpenChange={setOpen}>
        <DialogContent maxW={760} gap="$3" data-slot="github-pulls-dialog">
          <DialogTitle>{t('Pull requests · {repo}', { repo: fullName })}</DialogTitle>
          <DialogDescription>
            {t('Review, comment, open, or merge pull requests directly through the Hanzo GitHub App.')}
          </DialogDescription>
          <YStack maxH={520} overflowY="auto">
            <GitHubPullsList
              repo={fullName}
              allowCreate={allowCreate}
              defaultBase={defaultBase}
              compact
              onReview={
                onReview
                  ? (pr) => {
                      setOpen(false)
                      onReview(pr)
                    }
                  : undefined
              }
              onChanged={() => read.reload()}
            />
          </YStack>
        </DialogContent>
      </Dialog>
    </>
  )
}
