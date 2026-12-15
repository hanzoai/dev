import { afterEach, describe, expect, it, vi } from 'vitest'

import { baseHealth, baseOf, bases, collections, siteBaseEndpoints } from './base.ts'
import type { Target } from './call.ts'
import { activateRelease, releases } from './projects.ts'

const T: Target = { api: 'https://api.hanzo.ai', token: () => 'tok_test', org: 'sheroes' }

function mockFetchSequence(handlers: Array<(url: string, init: RequestInit) => Response>) {
  const seen: Array<{ method: string; url: string }> = []
  let idx = 0
  vi.stubGlobal(
    'fetch',
    vi.fn(async (input: string | URL, init: RequestInit = {}) => {
      const url = typeof input === 'string' ? input : input.toString()
      seen.push({ method: init.method ?? 'GET', url })
      const fn = handlers[idx++]
      if (!fn) throw new Error(`unexpected fetch #${idx}: ${init.method} ${url}`)
      return fn(url, init)
    }),
  )
  return seen
}

afterEach(() => {
  vi.unstubAllGlobals()
})

describe('site revisions (forward / back / rollback)', () => {
  it('lists releases newest-first and steps back then forward atomically', async () => {
    const seen = mockFetchSequence([
      () =>
        new Response(
          JSON.stringify([
            { releaseId: 'rel_v2', slug: 'sheroes', objects: 14, bytes: 42000, active: true, url: 'https://sheroes.hanzo.app', createdAt: 1700000200 },
            { releaseId: 'rel_v1', slug: 'sheroes', objects: 12, bytes: 39000, active: false, createdAt: 1700000100 },
          ]),
          { status: 200, headers: { 'Content-Type': 'application/json' } },
        ),
      () =>
        new Response(
          JSON.stringify({ releaseId: 'rel_v1', slug: 'sheroes', objects: 12, bytes: 39000, active: true, url: 'https://sheroes.hanzo.app', createdAt: 1700000100 }),
          { status: 200, headers: { 'Content-Type': 'application/json' } },
        ),
      () =>
        new Response(
          JSON.stringify({ releaseId: 'rel_v2', slug: 'sheroes', objects: 14, bytes: 42000, active: true, url: 'https://sheroes.hanzo.app', createdAt: 1700000200 }),
          { status: 200, headers: { 'Content-Type': 'application/json' } },
        ),
    ])

    const list = await releases(T, 'sheroes')
    expect(list).toHaveLength(2)
    expect(list[0]).toMatchObject({ id: 'rel_v2', active: true, objects: 14 })
    expect(list[1]).toMatchObject({ id: 'rel_v1', active: false, objects: 12 })

    // Step back (rollback to v1)
    const back = await activateRelease(T, 'sheroes', 'rel_v1')
    expect(back).toMatchObject({ id: 'rel_v1', active: true })

    // Step forward (restore v2)
    const forward = await activateRelease(T, 'sheroes', 'rel_v2')
    expect(forward).toMatchObject({ id: 'rel_v2', active: true })

    expect(seen).toEqual([
      { method: 'GET', url: 'https://api.hanzo.ai/v1/project/sheroes/releases' },
      { method: 'POST', url: 'https://api.hanzo.ai/v1/project/sheroes/releases/rel_v1/activate' },
      { method: 'POST', url: 'https://api.hanzo.ai/v1/project/sheroes/releases/rel_v2/activate' },
    ])
  })
})

describe('Hanzo Base integration', () => {
  it('reads Base health, org bases, collections, and derives site public-host Base URLs', async () => {
    const seen = mockFetchSequence([
      () => new Response(JSON.stringify({ service: 'base', status: 'ok' }), { status: 200 }),
      () => new Response(JSON.stringify([{ org: 'sheroes', exists: true, bytes: 8192 }]), { status: 200 }),
      () => new Response(JSON.stringify({ org: 'sheroes', exists: true, bytes: 8192 }), { status: 200 }),
      () =>
        new Response(
          JSON.stringify({ items: [{ id: 'col_1', name: 'posts', type: 'base', system: false }] }),
          { status: 200 },
        ),
    ])

    expect(await baseHealth(T)).toEqual({ service: 'base', status: 'ok' })
    expect(await bases(T)).toEqual([{ org: 'sheroes', exists: true, bytes: 8192 }])
    expect(await baseOf(T, 'sheroes')).toEqual({ org: 'sheroes', exists: true, bytes: 8192 })
    expect(await collections(T)).toEqual([{ id: 'col_1', name: 'posts', type: 'base', system: false }])

    expect(siteBaseEndpoints('https://sheroes.hanzo.app/community')).toEqual({
      api: 'https://sheroes.hanzo.app/v1/base',
      admin: 'https://sheroes.hanzo.app/_/',
      realtime: 'https://sheroes.hanzo.app/v1/realtime',
    })
    expect(siteBaseEndpoints('')).toBeNull()

    expect(seen.map((s) => `${s.method} ${s.url}`)).toEqual([
      'GET https://api.hanzo.ai/v1/base/health',
      'GET https://api.hanzo.ai/v1/base/bases',
      'GET https://api.hanzo.ai/v1/base/bases/sheroes',
      'GET https://api.hanzo.ai/v1/base/api/collections',
    ])
  })
})
