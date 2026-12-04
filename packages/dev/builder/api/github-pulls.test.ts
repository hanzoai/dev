import { afterEach, describe, expect, it, vi } from 'vitest'

import { Refusal, type Target } from './call.ts'
import {
  commentGitHubPull,
  createGitHubPull,
  githubPulls,
  resetGitHubPullEndpointCache,
  githubRepoPull,
  githubRepoPulls,
  mergeGitHubPull,
  updateGitHubPull,
} from './github.ts'
import { createIssue, updateIssue } from './work.ts'

const T: Target = { api: 'https://api.hanzo.ai', token: () => 'tok', org: 'hanzo' }

interface Seen {
  url: string
  method: string
  body: unknown
}

function answer(status: number, body: unknown) {
  const seen: Seen[] = []
  vi.stubGlobal(
    'fetch',
    vi.fn(async (url: string, init: RequestInit = {}) => {
      seen.push({
        url,
        method: init.method ?? 'GET',
        body: init.body ? JSON.parse(String(init.body)) : undefined,
      })
      return new Response(body === undefined ? null : JSON.stringify(body), {
        status,
        headers: { 'content-type': 'application/json' },
      })
    }),
  )
  return seen
}

const SAMPLE_PULL = {
  number: 42,
  repo: 'vella-org/rnc-landscaping-web',
  title: 'Add hero showcase and contact form',
  state: 'open',
  draft: false,
  url: 'https://github.com/vella-org/rnc-landscaping-web/pull/42',
  head: 'feat/hero-form',
  headRepo: 'zeekay/Rnc-landscaping-web',
  base: 'main',
  headSha: 'abc123def456',
  author: 'zeekay',
  authorAvatar: 'https://avatars.githubusercontent.com/u/1',
  body: 'Implements hero section + contact form.',
  createdAt: '2026-11-28T10:00:00Z',
  updatedAt: '2026-11-28T12:00:00Z',
  mergedAt: '',
}

afterEach(() => { resetGitHubPullEndpointCache(); vi.unstubAllGlobals() })

describe('githubPulls and githubRepoPulls (list endpoints)', () => {
  it('GETs /v1/provider/github/pulls with repo, state, and limit query parameters', async () => {
    const seen = answer(200, {
      pulls: [
        SAMPLE_PULL,
        { number: 0, title: 'malformed row dropped' },
      ],
      connected: true,
      total: 1,
    })

    const res = await githubPulls(T, { repo: ' vella-org/rnc-landscaping-web ', state: 'open', limit: 25 })
    expect(seen[0]).toEqual({
      method: 'GET',
      url: 'https://api.hanzo.ai/v1/provider/github/pulls?repo=vella-org%2Frnc-landscaping-web&state=open&limit=25',
      body: undefined,
    })
    expect(res).toEqual({
      pulls: [SAMPLE_PULL],
      connected: true,
      total: 1,
    })
  })

  it('GETs /v1/provider/github/repos/:owner/:repo/pulls with encoded path segments', async () => {
    const seen = answer(200, {
      pulls: [{ ...SAMPLE_PULL, state: 'closed', mergedAt: '2026-11-28T15:00:00Z' }],
      connected: true,
      total: 1,
    })

    const res = await githubRepoPulls(T, 'vella-org', 'rnc-landscaping-web', { state: 'closed', limit: 10 })
    expect(seen[0]).toEqual({
      method: 'GET',
      url: 'https://api.hanzo.ai/v1/provider/github/repos/vella-org/rnc-landscaping-web/pulls?state=closed&limit=10',
      body: undefined,
    })
    expect(res.pulls[0]?.state).toBe('merged')
    expect(res.connected).toBe(true)
  })

  it('gracefully returns empty pulls on HTTP 404 or 501 when backend has not rolled out PR endpoints yet', async () => {
    answer(404, { detail: 'not found' })
    expect(await githubPulls(T, { state: 'open' })).toEqual({ pulls: [], connected: false, total: 0 })

    answer(501, { detail: 'not implemented' })
    expect(await githubRepoPulls(T, 'hanzoai', 'dev')).toEqual({ pulls: [], connected: false, total: 0 })
  })

  it('propagates non-404/501 errors such as 403 or 500', async () => {
    answer(500, { detail: 'github upstream error' })
    await expect(githubPulls(T)).rejects.toMatchObject({ status: 500, message: 'github upstream error' })
  })
})

describe('githubRepoPull (detail endpoint)', () => {
  it('GETs /v1/provider/github/repos/:owner/:repo/pulls/:number and parses files, checks, and mergeable state', async () => {
    const seen = answer(200, {
      ...SAMPLE_PULL,
      mergeable: true,
      mergeableState: 'clean',
      additions: 120,
      deletions: 14,
      changedFiles: 3,
      commits: 2,
      files: ['src/App.tsx', 'src/Hero.tsx', 'src/Form.tsx'],
      checks: [
        { name: 'CI / build', state: 'success' },
        { name: 'CI / lint', state: 'pending' },
        { name: 'e2e', state: 'failure' },
      ],
    })

    const detail = await githubRepoPull(T, 'vella-org', 'rnc-landscaping-web', 42)
    expect(seen[0]).toEqual({
      method: 'GET',
      url: 'https://api.hanzo.ai/v1/provider/github/repos/vella-org/rnc-landscaping-web/pulls/42',
      body: undefined,
    })
    expect(detail).toMatchObject({
      number: 42,
      mergeable: true,
      mergeableState: 'clean',
      additions: 120,
      deletions: 14,
      changedFiles: 3,
      commits: 2,
      files: ['src/App.tsx', 'src/Hero.tsx', 'src/Form.tsx'],
      checks: [
        { name: 'CI / build', state: 'success' },
        { name: 'CI / lint', state: 'pending' },
        { name: 'e2e', state: 'failure' },
      ],
    })
  })

  it('preserves mergeable: null when GitHub has not computed mergeability yet', async () => {
    answer(200, { ...SAMPLE_PULL, mergeable: null, mergeableState: 'unknown' })
    const detail = await githubRepoPull(T, 'vella-org', 'rnc-landscaping-web', 42)
    expect(detail.mergeable).toBeNull()
    expect(detail.files).toEqual([])
    expect(detail.checks).toEqual([])
  })
})

describe('createGitHubPull, updateGitHubPull, and commentGitHubPull', () => {
  it('POSTs /v1/provider/github/repos/:owner/:repo/pulls with title, head, base, body, and draft', async () => {
    const seen = answer(201, { ...SAMPLE_PULL, draft: true })
    const created = await createGitHubPull(T, 'vella-org', 'rnc-landscaping-web', {
      title: '  Add hero showcase and contact form  ',
      head: 'feat/hero-form',
      base: 'main',
      body: 'Ready for review',
      draft: true,
    })
    expect(seen[0]).toEqual({
      method: 'POST',
      url: 'https://api.hanzo.ai/v1/provider/github/repos/vella-org/rnc-landscaping-web/pulls',
      body: {
        title: 'Add hero showcase and contact form',
        head: 'feat/hero-form',
        base: 'main',
        body: 'Ready for review',
        draft: true,
      },
    })
    expect(created.draft).toBe(true)
    expect(created.number).toBe(42)
  })

  it('validates title, head, and base before calling fetch on createGitHubPull', async () => {
    const spy = vi.fn()
    vi.stubGlobal('fetch', spy)
    await expect(createGitHubPull(T, 'o', 'r', { title: ' ', head: 'a', base: 'main' })).rejects.toThrow('pull request title')
    await expect(createGitHubPull(T, 'o', 'r', { title: 't', head: '', base: 'main' })).rejects.toThrow('head branch')
    await expect(createGitHubPull(T, 'o', 'r', { title: 't', head: 'a', base: ' ' })).rejects.toThrow('base branch')
    expect(spy).not.toHaveBeenCalled()
  })

  it('PATCHes /v1/provider/github/repos/:owner/:repo/pulls/:number to close, reopen, or edit a PR', async () => {
    const seen = answer(200, { ...SAMPLE_PULL, state: 'closed' })
    const updated = await updateGitHubPull(T, 'vella-org', 'rnc-landscaping-web', 42, { state: 'closed' })
    expect(seen[0]).toEqual({
      method: 'PATCH',
      url: 'https://api.hanzo.ai/v1/provider/github/repos/vella-org/rnc-landscaping-web/pulls/42',
      body: { state: 'closed' },
    })
    expect(updated.state).toBe('closed')
  })

  it('POSTs /v1/provider/github/repos/:owner/:repo/pulls/:number/comments and rejects empty comments', async () => {
    const seen = answer(201, {
      id: 901,
      url: 'https://github.com/vella-org/rnc-landscaping-web/pull/42#issuecomment-901',
      body: 'Looks great, shipping now!',
      author: 'vella',
      createdAt: '2026-11-28T13:00:00Z',
    })
    const comment = await commentGitHubPull(T, 'vella-org', 'rnc-landscaping-web', 42, '  Looks great, shipping now! ')
    expect(seen[0]).toEqual({
      method: 'POST',
      url: 'https://api.hanzo.ai/v1/provider/github/repos/vella-org/rnc-landscaping-web/pulls/42/comments',
      body: { body: 'Looks great, shipping now!' },
    })
    expect(comment).toEqual({
      id: 901,
      url: 'https://github.com/vella-org/rnc-landscaping-web/pull/42#issuecomment-901',
      body: 'Looks great, shipping now!',
      author: 'vella',
      createdAt: '2026-11-28T13:00:00Z',
    })

    const spy = vi.fn()
    vi.stubGlobal('fetch', spy)
    await expect(commentGitHubPull(T, 'vella-org', 'rnc-landscaping-web', 42, '   ')).rejects.toThrow('comment')
    expect(spy).not.toHaveBeenCalled()
  })
})

describe('mergeGitHubPull', () => {
  it('POSTs /v1/provider/github/repos/:owner/:repo/pulls/:number/merge with method and headSha', async () => {
    const seen = answer(200, {
      merged: true,
      sha: '999888777',
      message: 'Pull Request successfully merged',
      number: 42,
      repo: 'vella-org/rnc-landscaping-web',
      url: 'https://github.com/vella-org/rnc-landscaping-web/pull/42',
      method: 'squash',
    })

    const res = await mergeGitHubPull(T, 'vella-org', 'rnc-landscaping-web', 42, {
      method: 'squash',
      sha: 'abc123def456',
      title: 'Add hero showcase (#42)',
    })
    expect(seen[0]).toEqual({
      method: 'POST',
      url: 'https://api.hanzo.ai/v1/provider/github/repos/vella-org/rnc-landscaping-web/pulls/42/merge',
      body: {
        method: 'squash',
        sha: 'abc123def456',
        title: 'Add hero showcase (#42)',
      },
    })
    expect(res).toEqual({
      merged: true,
      sha: '999888777',
      message: 'Pull Request successfully merged',
      number: 42,
      repo: 'vella-org/rnc-landscaping-web',
      url: 'https://github.com/vella-org/rnc-landscaping-web/pull/42',
      method: 'squash',
    })
  })

  it('propagates 409 Conflict Refusal when branch has conflicts or headSha changed', async () => {
    answer(409, { detail: 'Head branch was modified. Review and try the merge again.' })
    const err = await mergeGitHubPull(T, 'vella-org', 'rnc-landscaping-web', 42, {
      method: 'squash',
      sha: 'stale_sha',
    }).catch((e: unknown) => e)
    expect(err).toBeInstanceOf(Refusal)
    expect((err as Refusal).status).toBe(409)
    expect((err as Refusal).message).toContain('Head branch was modified')
  })
})

describe('bi-directional /v1/task issue create & update', () => {
  it('POSTs /v1/task/projects/:key/issues and parses mirrored GitHub issue response', async () => {
    const seen = answer(201, {
      id: 'github:vella-org/rnc-landscaping-web#19',
      projectKey: 'rnc-landscaping-web',
      number: 19,
      kind: 'issue',
      repo: 'rnc-landscaping-web',
      extRef: 'github:vella-org/rnc-landscaping-web#19',
      title: 'Fix mobile header spacing',
      description: 'Navbar wraps on 390px screens',
      status: 'todo',
      priority: 'none',
      labels: [],
      url: 'https://github.com/vella-org/rnc-landscaping-web/issues/19',
    })

    const issue = await createIssue(T, 'rnc-landscaping-web', {
      title: 'Fix mobile header spacing',
      description: 'Navbar wraps on 390px screens',
    })
    expect(seen[0]).toEqual({
      method: 'POST',
      url: 'https://api.hanzo.ai/v1/task/projects/rnc-landscaping-web/issues',
      body: { title: 'Fix mobile header spacing', description: 'Navbar wraps on 390px screens' },
    })
    expect(issue).toMatchObject({
      repo: 'vella-org/rnc-landscaping-web',
      number: 19,
      sources: ['github'],
      url: 'https://github.com/vella-org/rnc-landscaping-web/issues/19',
    })
  })

  it('PATCHes /v1/task/projects/:key/issues/:num to close, reopen, or post a comment', async () => {
    const seen = answer(200, {
      id: 'github:vella-org/rnc-landscaping-web#19',
      projectKey: 'rnc-landscaping-web',
      number: 19,
      kind: 'issue',
      extRef: 'github:vella-org/rnc-landscaping-web#19',
      title: 'Fix mobile header spacing',
      status: 'done',
      priority: 'none',
      labels: [],
    })

    const updated = await updateIssue(T, 'rnc-landscaping-web', 19, {
      status: 'done',
      comment: 'Resolved in PR #42',
    })
    expect(seen[0]).toEqual({
      method: 'PATCH',
      url: 'https://api.hanzo.ai/v1/task/projects/rnc-landscaping-web/issues/19',
      body: { status: 'done', comment: 'Resolved in PR #42' },
    })
    expect(updated?.state).toBe('closed')
  })
})
