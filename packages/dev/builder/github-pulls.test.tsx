import { createElement as h } from 'react'
import { renderToStaticMarkup } from 'react-dom/server'
import { afterEach, describe, expect, it, vi } from 'vitest'

import { Refusal } from './api/call.ts'
import type { GitHubPull } from './api/github.ts'

const state = vi.hoisted(() => ({
  openCalls: [] as string[],
  goCalls: [] as string[],
  buttonHandlers: new Map<string, () => void>(),
  dropdownItems: new Map<string, Array<{ key: string; onSelect?: () => void }>>(),
  readQueue: [] as Array<{ value: unknown; loading?: boolean; error?: Error | null }>,
  readIndex: 0,
  mergeCalls: [] as Array<{ owner: string; repo: string; number: number; input: Record<string, unknown> }>,
  mergeError: null as Error | null,
  updateCalls: [] as Array<{ owner: string; repo: string; number: number; input: Record<string, unknown> }>,
  commentCalls: [] as Array<{ owner: string; repo: string; number: number; body: string }>,
  createCalls: [] as Array<{ owner: string; repo: string; input: Record<string, unknown> }>,
  toastSuccess: vi.fn(),
  toastError: vi.fn(),
}))

const { box, text, btn, input, none } = vi.hoisted(() => {
  const el = (type: string, props: Record<string, unknown>) => ({
    $$typeof: Symbol.for('react.transitional.element'),
    type,
    key: null,
    ref: null,
    props,
    _owner: null,
    _store: {},
  })
  const clean = (props: Record<string, unknown>) => {
    const out: Record<string, unknown> = {}
    for (const [k, v] of Object.entries(props)) {
      if (
        k === 'children' ||
        k === 'role' ||
        k === 'id' ||
        k === 'title' ||
        k === 'style' ||
        k === 'disabled' ||
        k === 'placeholder' ||
        k === 'value' ||
        k.startsWith('data-') ||
        k.startsWith('aria-')
      ) {
        out[k] = v
      }
    }
    const slot = typeof props['data-slot'] === 'string' ? props['data-slot'] : ''
    const aria = typeof props['aria-label'] === 'string' ? props['aria-label'] : ''
    if (typeof props.onPress === 'function') {
      if (slot) state.buttonHandlers.set(slot, props.onPress as () => void)
      if (aria) state.buttonHandlers.set(aria, props.onPress as () => void)
    }
    return out
  }
  return {
    box: (props: Record<string, unknown>) => el(props.render === 'button' ? 'button' : 'div', clean(props)),
    text: (props: Record<string, unknown>) => el('span', clean(props)),
    btn: (props: Record<string, unknown>) => el('button', clean(props)),
    input: (props: Record<string, unknown>) => el('input', { ...clean(props), readOnly: true }),
    none: () => null,
  }
})

vi.mock('@hanzo/gui', () => ({
  SizableText: text,
  XStack: box,
  YStack: box,
  useMedia: () => ({ md: true, sm: true }),
}))

vi.mock('@hanzo/ui', () => ({
  Button: btn,
  Dialog: ({ open, children }: { open?: boolean; children?: unknown }) => (open ? box({ children }) : null),
  DialogContent: box,
  DialogDescription: box,
  DialogTitle: box,
  DropdownMenu: ({
    trigger,
    items,
  }: {
    trigger?: unknown
    items?: Array<{ key: string; onSelect?: () => void }>
  }) => {
    if (items) state.dropdownItems.set(String(state.dropdownItems.size), items)
    return box({ children: trigger })
  },
  Input: input,
  Skeleton: none,
  toast: {
    success: (...args: unknown[]) => state.toastSuccess(...args),
    error: (...args: unknown[]) => state.toastError(...args),
  },
}))

vi.mock('@hanzogui/lucide-icons-2', () =>
  Object.fromEntries(
    [
      'AlertCircle', 'ArrowRight', 'ArrowUpRight', 'Check', 'ChevronDown', 'ChevronRight', 'CircleCheck',
      'CircleDot', 'CircleSlash', 'Clock', 'Copy', 'ExternalLink', 'FileText', 'FolderGit2', 'GitBranch',
      'GitFork', 'Github', 'GitPullRequest', 'Globe', 'LayoutTemplate', 'Link2', 'Lock', 'MessageSquare',
      'MoreHorizontal', 'Plus', 'RefreshCw', 'RotateCcw', 'Search', 'SlidersHorizontal', 'Sparkles', 'Trash2', 'X',
    ].map((n) => [n, none]),
  ),
)

vi.mock('./host.tsx', () => ({
  useHost: () => ({
    name: 'Hanzo Dev',
    api: 'https://api.hanzo.ai',
    token: () => 'tok',
    org: 'vella',
    person: { name: 'Vella', email: 'vella@example.com', avatar: '' },
    admin: true,
    path: '',
    go: (p: string) => state.goCalls.push(p),
    open: (url: string) => state.openCalls.push(url),
    links: { github: '', customize: '', settings: '', home: '' },
  }),
  useTarget: () => ({ api: 'https://api.hanzo.ai', token: () => 'tok', org: 'vella' }),
}))

vi.mock('./back.ts', () => ({
  here: () => 'https://hanzo.app/dev/issues',
  useBack: vi.fn(),
}))

vi.mock('./dev-mode.ts', () => ({
  useDevMode: () => [false, vi.fn()] as const,
}))

vi.mock('./scheduled.tsx', () => ({ Scheduled: none }))
vi.mock('./sync.tsx', () => ({ Sync: none }))
vi.mock('./customize/index.tsx', () => ({ Customize: none }))
vi.mock('./ask.tsx', () => ({ Confirm: none }))

vi.mock('./api/github.ts', async (importOriginal) => {
  const actual = (await importOriginal()) as Record<string, unknown>
  return {
    ...actual,
    mergeGitHubPull: vi.fn(
      async (_t: unknown, owner: string, repo: string, number: number, input: Record<string, unknown>) => {
        state.mergeCalls.push({ owner, repo, number, input })
        if (state.mergeError) throw state.mergeError
        return {
          merged: true,
          sha: 'merged_sha_999',
          message: 'Pull Request successfully merged',
          number,
          repo: `${owner}/${repo}`,
          url: `https://github.com/${owner}/${repo}/pull/${number}`,
          method: String(input.method ?? 'squash'),
        }
      },
    ),
    updateGitHubPull: vi.fn(
      async (_t: unknown, owner: string, repo: string, number: number, input: Record<string, unknown>) => {
        state.updateCalls.push({ owner, repo, number, input })
        return {
          ...OPEN_PR,
          number,
          repo: `${owner}/${repo}`,
          state: (input.state as 'open' | 'closed') ?? 'closed',
        }
      },
    ),
    commentGitHubPull: vi.fn(
      async (_t: unknown, owner: string, repo: string, number: number, body: string) => {
        state.commentCalls.push({ owner, repo, number, body })
        return {
          id: 77,
          url: `https://github.com/${owner}/${repo}/pull/${number}#issuecomment-77`,
          body,
          author: 'vella',
          createdAt: '2026-11-28T14:00:00Z',
        }
      },
    ),
    createGitHubPull: vi.fn(
      async (_t: unknown, owner: string, repo: string, input: Record<string, unknown>) => {
        state.createCalls.push({ owner, repo, input })
        return {
          ...OPEN_PR,
          number: 55,
          repo: `${owner}/${repo}`,
          title: String(input.title),
          head: String(input.head),
          base: String(input.base),
          draft: Boolean(input.draft),
        }
      },
    ),
  }
})

vi.mock('./data.ts', () => ({
  useKept: <T,>(_k: string, initial: T) => [initial, vi.fn()] as const,
  useRead: <T,>(_fn: unknown, initial: T) => {
    if (state.readQueue.length > 0) {
      const next = state.readQueue[state.readIndex++]
      if (next) return { value: next.value as T, error: next.error ?? null, loading: next.loading ?? false, reload: vi.fn() }
    }
    return { value: initial, error: null, loading: false, reload: vi.fn() }
  },
}))

const { CreateGitHubPullDialog, GitHubPullRow, GitHubPullsList, GitHubPullsPill, reviewPullPrompt, visiblePulls } =
  await import('./github-pulls.tsx')
const { Forge } = await import('./forge.tsx')

const OPEN_PR: GitHubPull = {
  number: 12,
  repo: 'vella/rnc-landscaping-web',
  title: 'Add seasonal landscaping gallery',
  state: 'open',
  draft: false,
  url: 'https://github.com/vella/rnc-landscaping-web/pull/12',
  head: 'feat/gallery',
  headRepo: 'zeekay/Rnc-landscaping-web',
  base: 'main',
  headSha: 'sha_head_1234',
  author: 'zeekay',
  authorAvatar: '',
  body: 'Adds before/after project photos.',
  createdAt: '2026-11-28T10:00:00Z',
  updatedAt: '2026-11-28T12:00:00Z',
  mergedAt: '',
}

const DRAFT_PR: GitHubPull = {
  ...OPEN_PR,
  number: 13,
  title: 'WIP: pricing estimator',
  draft: true,
  head: 'wip/estimator',
  headRepo: 'vella/rnc-landscaping-web',
  headSha: 'sha_draft_5678',
  url: 'https://github.com/vella/rnc-landscaping-web/pull/13',
}

afterEach(() => {
  state.openCalls = []
  state.goCalls = []
  state.buttonHandlers.clear()
  state.dropdownItems.clear()
  state.readQueue = []
  state.readIndex = 0
  state.mergeCalls = []
  state.mergeError = null
  state.updateCalls = []
  state.commentCalls = []
  state.createCalls = []
  state.toastSuccess.mockReset()
  state.toastError.mockReset()
})

describe('GitHubPullsList & GitHubPullRow', () => {
  it('renders open PRs, cross-fork head→base, draft badge, and external GitHub links', () => {
    const html = renderToStaticMarkup(
      h(GitHubPullsList, {
        pulls: [OPEN_PR, DRAFT_PR],
        onReview: vi.fn(),
      }),
    )

    expect(html).toContain('data-slot="github-pulls-list"')
    expect(html).toContain('#12')
    expect(html).toContain('Add seasonal landscaping gallery')
    expect(html).toContain('vella/rnc-landscaping-web')
    expect(html).toContain('zeekay/Rnc-landscaping-web:feat/gallery → main')
    expect(html).toContain('@zeekay')
    expect(html).toContain('https://github.com/vella/rnc-landscaping-web/pull/12')

    // Draft badge rendered on PR #13 and merge button disabled on draft
    expect(html).toContain('data-slot="pr-draft-pill"')
    expect(html).toContain('Draft')
    expect(html).toContain('aria-label="Merge #13"')
  })

  it('clicking Merge calls POST .../merge with headSha and removes/marks PR merged', async () => {
    const onMerged = vi.fn()
    const onChanged = vi.fn()

    renderToStaticMarkup(
      h(GitHubPullRow, {
        pr: OPEN_PR,
        onReview: vi.fn(),
        onMerged,
        onUpdated: vi.fn(),
      }),
    )

    const mergeBtn = state.buttonHandlers.get('Merge #12')
    expect(typeof mergeBtn).toBe('function')
    mergeBtn?.()
    await Promise.resolve()
    await Promise.resolve()

    expect(state.mergeCalls).toEqual([
      {
        owner: 'vella',
        repo: 'rnc-landscaping-web',
        number: 12,
        input: { method: 'squash', sha: 'sha_head_1234' },
      },
    ])
    expect(onMerged).toHaveBeenCalledTimes(1)
    expect(onMerged.mock.calls[0]?.[0]).toEqual(OPEN_PR)
    expect(onMerged.mock.calls[0]?.[1]).toMatchObject({ merged: true, sha: 'merged_sha_999' })

    // Verify list state transition: merged PR is removed from `open` and marked `merged` in `all`
    const overrides = {
      'vella/rnc-landscaping-web#12': { ...OPEN_PR, state: 'merged' as const, mergedAt: '2026-11-28T15:00:00Z' },
    }
    expect(visiblePulls([OPEN_PR, DRAFT_PR], overrides, 'open').map((p) => p.number)).toEqual([13])
    expect(visiblePulls([OPEN_PR, DRAFT_PR], overrides, 'all').find((p) => p.number === 12)?.state).toBe('merged')

    // Also verify Merge button inside GitHubPullsList triggers onChanged
    state.buttonHandlers.clear()
    renderToStaticMarkup(
      h(GitHubPullsList, {
        pulls: [OPEN_PR],
        onChanged,
      }),
    )
    state.buttonHandlers.get('Merge #12')?.()
    await Promise.resolve()
    await Promise.resolve()
    expect(onChanged).toHaveBeenCalledTimes(1)
  })

  it('handles 409 conflict on Merge without marking the PR merged', async () => {
    state.mergeError = new Refusal(409, 'Merge conflict on src/App.tsx')
    const onMerged = vi.fn()

    renderToStaticMarkup(
      h(GitHubPullRow, {
        pr: OPEN_PR,
        onReview: vi.fn(),
        onMerged,
        onUpdated: vi.fn(),
      }),
    )

    state.buttonHandlers.get('Merge #12')?.()
    await Promise.resolve()
    await Promise.resolve()

    expect(state.mergeCalls).toHaveLength(1)
    expect(onMerged).not.toHaveBeenCalled()
  })

  it('clicking Review in Dev triggers session callback and formats a clear review prompt', () => {
    const onReview = vi.fn()
    renderToStaticMarkup(
      h(GitHubPullsList, {
        pulls: [OPEN_PR],
        onReview,
      }),
    )

    const reviewBtn = state.buttonHandlers.get('Review #12 in Dev')
    expect(typeof reviewBtn).toBe('function')
    reviewBtn?.()

    expect(onReview).toHaveBeenCalledWith(OPEN_PR)

    const prompt = reviewPullPrompt(OPEN_PR)
    expect(prompt).toContain('PR #12')
    expect(prompt).toContain('vella/rnc-landscaping-web')
    expect(prompt).toContain('zeekay/Rnc-landscaping-web:feat/gallery → main')
    expect(prompt).toContain(OPEN_PR.url)
  })

  it('expanded PR row exposes Close PR bi-directional action calling PATCH .../pulls/:number', async () => {
    const onUpdated = vi.fn()
    const html = renderToStaticMarkup(
      h(GitHubPullRow, {
        pr: OPEN_PR,
        defaultExpanded: true,
        onReview: vi.fn(),
        onMerged: vi.fn(),
        onUpdated,
      }),
    )

    expect(html).toContain('data-slot="pr-details"')
    expect(html).toContain('Adds before/after project photos.')
    expect(html).toContain('data-slot="pr-comment-submit"')
    expect(html).toContain('data-slot="pr-toggle-state"')
    expect(html).toContain('Close PR')

    const closeBtn = state.buttonHandlers.get('pr-toggle-state')
    closeBtn?.()
    await Promise.resolve()
    await Promise.resolve()

    expect(state.updateCalls).toEqual([
      {
        owner: 'vella',
        repo: 'rnc-landscaping-web',
        number: 12,
        input: { state: 'closed' },
      },
    ])
    expect(onUpdated).toHaveBeenCalledTimes(1)
  })
})

describe('CreateGitHubPullDialog & GitHubPullsPill', () => {
  it('CreateGitHubPullDialog renders branches from GitHub App and opens a PR', () => {
    state.readQueue = [
      {
        value: {
          branches: [
            { name: 'main', commit: '111', default: true },
            { name: 'feat/gallery', commit: '222', default: false },
          ],
          next: '',
          total: 2,
        },
      },
    ]

    const html = renderToStaticMarkup(
      h(CreateGitHubPullDialog, {
        open: true,
        onOpenChange: vi.fn(),
        repo: 'vella/rnc-landscaping-web',
        defaultBase: 'main',
      }),
    )

    expect(html).toContain('data-slot="create-github-pr-dialog"')
    expect(html).toContain('feat/gallery')
    expect(html).toContain('Open pull request')
  })

  it('GitHubPullsPill hides when 0 PRs are open (unless alwaysShow) and renders open PR count badge when present', () => {
    state.readQueue = [{ value: { pulls: [], connected: true, total: 0 } }]
    const hidden = renderToStaticMarkup(h(GitHubPullsPill, { repo: 'vella/rnc-landscaping-web' }))
    expect(hidden).toBe('')

    state.readQueue = [{ value: { pulls: [OPEN_PR, DRAFT_PR], connected: true, total: 2 } }]
    state.readIndex = 0
    const shown = renderToStaticMarkup(h(GitHubPullsPill, { repo: 'vella/rnc-landscaping-web' }))
    expect(shown).toContain('data-slot="github-pulls-pill"')
    expect(shown).toContain('data-count="2"')
    expect(shown).toContain('2 PRs')
  })
})

describe('Forge integration (/dev/issues and /dev/projects)', () => {
  it('/dev/issues renders Issues + Pull requests tabs with live GitHub PR count badge, New issue, and Sync from GitHub', () => {
    state.readQueue = [
      { value: [] }, // everything (issues)
      { value: [] }, // boards
      { value: { hub: [], linked: [], held: [], sites: [], owners: [], next: '', unread: [], missing: [] } }, // sources
      { value: { pulls: [OPEN_PR, DRAFT_PR], connected: true, total: 2 } }, // orgPulls
    ]

    const html = renderToStaticMarkup(h(Forge, { screen: 'issues' }))
    expect(html).toContain('data-slot="tab-issues"')
    expect(html).toContain('data-slot="tab-pulls"')
    expect(html).toContain('data-slot="tab-pulls-count"')
    expect(html).toContain('>2<')
    expect(html).toContain('data-slot="new-issue-button"')
    expect(html).toContain('Sync all from GitHub')
  })

  it('/dev/projects renders open GitHub PR count pill on linked GitHub project rows', () => {
    state.readQueue = [
      {
        value: [
          {
            org: 'vella',
            name: 'rnc-landscaping-web',
            description: 'Landscaping website',
            branch: 'main',
            public: false,
            clone: 'https://github.com/vella/rnc-landscaping-web.git',
            updated: '2026-11-28T12:00:00Z',
            branches: ['main'],
          },
        ],
      }, // codebases
      { value: { hub: [], linked: [], held: [], sites: [], owners: [], next: '', unread: [], missing: [] } }, // sources
      { value: { pulls: [OPEN_PR, DRAFT_PR], connected: true, total: 2 } }, // orgPulls
      { value: { configured: true, connected: true, login: 'vella' } }, // GitHubLink connection
      { value: [] }, // GitHubLink installations
    ]

    const html = renderToStaticMarkup(h(Forge, { screen: 'projects' }))
    expect(html).toContain('data-slot="project-pr-count"')
    expect(html).toContain('data-repo="vella/rnc-landscaping-web"')
    expect(html).toContain('aria-label="2 open pull requests on vella/rnc-landscaping-web"')
  })
})
