import { describe, expect, it } from 'vitest'

import { formatSessionLabel, isSandboxHeld, sessionBucket } from '../run-mode.ts'

describe('isSandboxHeld', () => {
  it('returns true for explicit cloud sandbox sessions', () => {
    expect(
      isSandboxHeld({
        environment: 'sandbox',
        sandbox: 'sbx-123',
        host: '',
        kind: 'coding',
      }),
    ).toBe(true)
    expect(
      isSandboxHeld({
        environment: '',
        sandbox: 'sbx-456',
        host: '',
        kind: 'coding',
      }),
    ).toBe(true)
  })

  it('returns false for routed machine sessions', () => {
    expect(
      isSandboxHeld({
        environment: 'mac-studio',
        sandbox: '',
        host: 'mac-studio',
        kind: 'coding',
      }),
    ).toBe(false)
  })

  it('returns false for local CLI and daemon sessions registered with a machine host', () => {
    expect(
      isSandboxHeld({
        environment: '',
        sandbox: '',
        host: 'antje-macbook',
        kind: 'process',
      }),
    ).toBe(false)
    expect(
      isSandboxHeld({
        environment: '',
        sandbox: '',
        host: 'antje-macbook',
        kind: 'tmux',
      }),
    ).toBe(false)
    expect(
      isSandboxHeld({
        environment: '',
        sandbox: '',
        host: 'antje-macbook',
        kind: 'claude',
      }),
    ).toBe(false)
  })

  it('falls back safely when record is absent or legacy coding without host', () => {
    expect(isSandboxHeld(null)).toBe(false)
    expect(
      isSandboxHeld({
        environment: '',
        sandbox: '',
        host: '',
        kind: 'coding',
      }),
    ).toBe(true)
  })
})

describe('sessionBucket', () => {
  it('sorts running into working, paused into waiting, and everything else into done', () => {
    expect(sessionBucket('running')).toBe('working')
    expect(sessionBucket('paused')).toBe('waiting')
    expect(sessionBucket('done')).toBe('done')
    expect(sessionBucket('stopped')).toBe('done')
    expect(sessionBucket('error')).toBe('done')
  })
})

describe('formatSessionLabel', () => {
  it('appends machine host when present and falls back cleanly', () => {
    expect(formatSessionLabel({ title: 'kubectl logs -f deploy/api', host: 'build-box' }, 'New session')).toBe(
      'kubectl logs -f deploy/api · build-box',
    )
    expect(formatSessionLabel({ title: '', host: 'macbook' }, 'New session')).toBe('New session · macbook')
    expect(formatSessionLabel({ title: 'Redesign pricing', host: '' }, 'New session')).toBe('Redesign pricing')
  })
})
