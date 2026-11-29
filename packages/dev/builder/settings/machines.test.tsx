import { readFileSync } from 'node:fs'
import { fileURLToPath } from 'node:url'
import { createElement as h } from 'react'
import { renderToStaticMarkup } from 'react-dom/server'
import { beforeEach, describe, expect, it, vi } from 'vitest'

import { machine, type Machine } from '../api/machines.ts'

const { state, box, btn, copyBtn, input, none } = vi.hoisted(() => {
  const el = (type: string, props: Record<string, unknown>) => ({
    $$typeof: Symbol.for('react.transitional.element'),
    type,
    key: null,
    ref: null,
    props,
    _owner: null,
    _store: {},
  })
  const state: {
    machines: Machine[]
    devMode: boolean
    local: { host?: () => Promise<string>; pick: () => Promise<{ path: string } | null> } | null
  } = {
    machines: [],
    devMode: false,
    local: null,
  }
  return {
    state,
    box: ({
      children,
      role,
      'data-slot': slot,
      'aria-label': ariaLabel,
    }: {
      children?: unknown
      role?: string
      'data-slot'?: string
      'aria-label'?: string
    }) => el('div', { role, 'data-slot': slot, 'aria-label': ariaLabel, children }),
    btn: ({ children, disabled, 'aria-label': ariaLabel }: { children?: unknown; disabled?: boolean; 'aria-label'?: string }) =>
      el('button', { disabled, 'aria-label': ariaLabel, children }),
    copyBtn: ({ value, label }: { value: string; label?: string }) => el('button', { 'data-copy': value, 'aria-label': label }),
    input: ({ value, 'aria-label': ariaLabel }: { value?: string; 'aria-label'?: string }) => el('input', { value, readOnly: true, 'aria-label': ariaLabel }),
    none: () => null,
  }
})

vi.mock('@hanzo/gui', () => ({ SizableText: box, XStack: box, YStack: box }))
vi.mock('@hanzo/ui', () => ({
  Button: btn,
  Dialog: ({ open, children }: { open?: boolean; children?: unknown }) => (open ? box({ children }) : null),
  DialogContent: box,
  DialogTitle: box,
  DropdownMenu: ({ trigger }: { trigger?: unknown }) => box({ children: trigger }),
  Input: input,
  Tooltip: box,
  TooltipContent: box,
  TooltipProvider: box,
  TooltipTrigger: box,
}))
vi.mock('@hanzo/ui/product', () => ({ CopyButton: copyBtn }))
vi.mock('@hanzogui/lucide-icons-2', () =>
  Object.fromEntries(
    [
      'Activity',
      'AlertTriangle',
      'ChevronDown',
      'ChevronUp',
      'Cloud',
      'Cpu',
      'FileText',
      'FolderOpen',
      'FolderPlus',
      'HardDrive',
      'Info',
      'Laptop',
      'MoreHorizontal',
      'Plus',
      'Server',
      'Terminal',
      'Zap',
    ].map((n) => [n, none]),
  ),
)
vi.mock('../data.ts', () => ({
  useRead: () => ({ value: state.machines, loading: false, error: null, reload: () => {} }),
}))
vi.mock('../dev-mode.ts', async (actual) => {
  const real = await actual<typeof import('../dev-mode.ts')>()
  return { ...real, useDevMode: () => [state.devMode, () => {}] as const }
})
vi.mock('../host.tsx', () => ({
  useHost: () => ({ admin: true, go: () => {}, person: { name: 'Dave', email: 'dave@acme.test', avatar: '' } }),
  useLocal: () => state.local,
  useTarget: () => ({ api: 'https://api.hanzo.ai', token: () => 'tok', org: 'acme' }),
}))
vi.mock('../names.ts', async (actual) => {
  const real = await actual<typeof import('../names.ts')>()
  return { ...real, useDeviceNames: () => ({}) }
})
vi.mock('../ask.tsx', () => ({ Confirm: none, Rename: none }))
vi.mock('./ui.tsx', () => ({
  Card: box,
  Field: box,
  Group: ({ title, detail, children }: { title?: string; detail?: string; children?: unknown }) => box({ children: [title, detail, children] }),
  Heading: ({ title, detail }: { title?: string; detail?: string }) => box({ children: [title, detail] }),
  Note: ({ children }: { children?: string }) => (children ? box({ role: 'status', children }) : null),
  Once: ({ value, children }: { value?: string; children?: unknown }) => box({ children: [value, children] }),
  Row: ({ title, detail, trailing }: { title?: string; detail?: string; trailing?: unknown }) => box({ children: [title, detail, trailing] }),
  Soft: box,
}))

const { Machines, RunnerCommands } = await import('./machines.tsx')
const { Shared } = await import('./shared.tsx')

const stripTags = (html: string): string =>
  html
    .replace(/<[^>]+>/g, '')
    .replace(/&lt;/g, '<')
    .replace(/&gt;/g, '>')
    .replace(/&amp;/g, '&')
    .replace(/&quot;/g, '"')

beforeEach(() => {
  state.machines = []
  state.devMode = false
  state.local = null
})

describe('Settings → Machines (§3.17, §3.2, §3.18)', () => {
  it('never references removed hanzo code --serve or --target commands in machines.tsx source', () => {
    const src = readFileSync(fileURLToPath(new URL('./machines.tsx', import.meta.url)), 'utf8')
    expect(src).not.toContain('hanzo code --serve')
    expect(src).not.toContain('hanzo link --target')
    expect(src).not.toContain('hanzo run --target')
    expect(src).toContain('hanzo link --title')
    expect(src).toContain('hanzo link grant <folder>')
    expect(src).toContain('hanzo link revoke <folder>')
  })

  it('renders supported runner and folder commands in RunnerCommands for default and named machines', () => {
    const generic = renderToStaticMarkup(h(RunnerCommands, { showInstall: true }))
    expect(stripTags(generic)).toContain('hanzo link --title <name>')
    expect(stripTags(generic)).toContain('hanzo link grant <folder>')
    expect(stripTags(generic)).toContain('hanzo link revoke <folder>')
    expect(stripTags(generic)).toContain('curl -fsSL https://hanzo.sh | sh')
    expect(generic).toContain('data-copy="hanzo link --title &lt;name&gt;"')
    expect(generic).toContain('data-copy="hanzo link grant &lt;folder&gt;"')
    expect(generic).not.toContain('hanzo code --serve')
    expect(generic).not.toContain('--target')

    const named = renderToStaticMarkup(h(RunnerCommands, { title: 'My Studio' }))
    expect(stripTags(named)).toContain('hanzo link --title "My Studio"')
    expect(named).toContain('data-copy="hanzo link --title &quot;My Studio&quot;"')
    expect(stripTags(named)).toContain('hanzo link grant <folder>')
    expect(stripTags(named)).toContain('hanzo link revoke <folder>')
    expect(named).not.toContain('curl -fsSL')
  })

  it('renders supported hanzo link --title and link grant/revoke commands in the empty state', () => {
    state.machines = []
    const html = renderToStaticMarkup(h(Machines))
    const text = stripTags(html)
    expect(text).toContain('hanzo link --title <name>')
    expect(text).toContain('hanzo link grant <folder>')
    expect(text).toContain('hanzo link revoke <folder>')
    expect(html).not.toContain('hanzo code --serve')
    expect(html).not.toContain('--target')
  })

  it('uses hanzo link --title and hanzo link grant in devMode row and expanded details', () => {
    state.devMode = true
    state.machines = [
      machine({
        id: 'tgt_1',
        label: 'workshop',
        kind: 'gpu',
        status: 'online',
        host: 'spark',
        metricsAt: '2026-11-25T10:00:00Z',
        folders: ['/home/z/work'],
      }),
    ]
    const html = renderToStaticMarkup(h(Machines))
    expect(html).toContain('data-copy="hanzo link --title workshop"')
    expect(html).toContain('data-copy="hanzo link grant &lt;folder&gt;"')
    expect(html).not.toContain('--target')
    expect(html).not.toContain('hanzo code --serve')
  })

  it('shows the inline zero-granted-folders notice on web and preserves Desktop None yet wording', () => {
    const empty = machine({ id: 'tgt_1', label: 'box', host: 'box', kind: 'laptop', status: 'online', folders: [] })
    const webHtml = renderToStaticMarkup(h(Shared, { m: empty, here: false, onChanged: () => {} }))
    expect(webHtml).toContain('data-slot="no-folders-notice"')
    expect(stripTags(webHtml)).toContain('No folder granted yet — run hanzo link grant <folder> on this machine so cloud runs can work in your files.')
    expect(webHtml).not.toContain('role="status"')

    state.local = { pick: async () => null }
    const desktopHtml = renderToStaticMarkup(h(Shared, { m: empty, here: true, onChanged: () => {} }))
    expect(desktopHtml).toContain('data-slot="no-folders-notice"')
    expect(stripTags(desktopHtml)).toContain('None yet.')
    expect(stripTags(desktopHtml)).toContain('No folder granted yet — run hanzo link grant <folder> on this machine so cloud runs can work in your files.')
    expect(stripTags(desktopHtml)).toContain('Let the web use a folder…')

    const granted = machine({ id: 'tgt_2', label: 'box', host: 'box', kind: 'laptop', status: 'online', folders: ['/home/dave/site'] })
    const grantedHtml = renderToStaticMarkup(h(Shared, { m: granted, here: false, onChanged: () => {} }))
    expect(grantedHtml).not.toContain('data-slot="no-folders-notice"')
    expect(stripTags(grantedHtml)).toContain('/home/dave/site')
  })

  it('displays compact AGENTS.md short hash badge from instructionsHash, meta, or labels without drift when consistent', () => {
    state.machines = [
      machine({
        id: 'tgt_1',
        label: 'spark',
        kind: 'gpu',
        status: 'online',
        metricsAt: '2026-11-25T10:00:00Z',
        meta: { instructionsHash: 'sha256:27B3FB97ABCDEF0123456789' },
        folders: ['/work'],
      }),
      machine({
        id: 'tgt_2',
        label: 'halo',
        kind: 'gpu',
        status: 'online',
        metricsAt: '2026-11-25T10:00:00Z',
        labels: { instructionsHash: '27b3fb97abcdef0123456789' },
        folders: ['/work'],
      }),
      machine({
        id: 'tgt_3',
        label: 'mbp',
        kind: 'laptop',
        status: 'online',
        metricsAt: '2026-11-25T10:00:00Z',
        folders: [],
      }),
    ]
    const html = renderToStaticMarkup(h(Machines))
    const text = stripTags(html)
    expect(html.match(/data-slot="instructions-hash"/g)).toHaveLength(2)
    expect(text).toContain('AGENTS.md 27b3fb97')
    expect(html).not.toContain('data-slot="instructions-drift"')
    expect(html).not.toContain('differs across machines')
    // Machine tgt_3 has empty folders so it gets the inline warning; tgt_1 and tgt_2 do not.
    expect(html.match(/data-slot="no-folders-notice"/g)).toHaveLength(1)
  })

  it('flags org-wide drift and highlights badges when linked machines report different instruction hashes', () => {
    state.machines = [
      machine({
        id: 'tgt_1',
        label: 'spark',
        kind: 'gpu',
        status: 'online',
        metricsAt: '2026-11-25T10:00:00Z',
        instructionsHash: '27b3fb9711111111',
        folders: ['/work'],
      }),
      machine({
        id: 'tgt_2',
        label: 'halo',
        kind: 'gpu',
        status: 'online',
        metricsAt: '2026-11-25T10:00:00Z',
        meta: { instructionsHash: '9f4a01c299999999' },
        folders: ['/work'],
      }),
    ]
    const html = renderToStaticMarkup(h(Machines))
    const text = stripTags(html)
    expect(html).toContain('data-slot="instructions-drift"')
    expect(text).toContain('Instructions mismatch across machines')
    expect(text).toContain('27b3fb97, 9f4a01c2')
    expect(text).toContain('AGENTS.md 27b3fb97')
    expect(text).toContain('AGENTS.md 9f4a01c2')
    expect(html).toContain('differs across machines')
  })
})
