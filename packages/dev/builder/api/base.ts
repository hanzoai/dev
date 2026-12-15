/**
 * Hanzo Base integration: per-org embedded database, collections, realtime, and
 * published-site public host endpoints (/v1/base, /v1/realtime, /_/).
 *
 *   GET /v1/base/health           → { service: 'base', status: 'ok' }
 *   GET /v1/base/bases            → BaseInfo[] (one per org in the caller's IAM memberships)
 *   GET /v1/base/bases/{org}      → BaseInfo
 *   GET /v1/base/api/collections  → BaseCollection[] (caller's active org Base schema)
 */
import { call, seg, type Target } from './call.ts'

export interface BaseHealth {
  service: string
  status: string
}

export interface BaseInfo {
  org: string
  exists: boolean
  bytes: number
}

export interface BaseCollection {
  id: string
  name: string
  type: string
  system: boolean
}

const str = (v: unknown): string => (typeof v === 'string' ? v : '')
const num = (v: unknown): number => (typeof v === 'number' && Number.isFinite(v) ? v : 0)

export async function baseHealth(t: Target): Promise<BaseHealth> {
  const raw = (await call<unknown>(t, 'GET', '/v1/base/health')) as Record<string, unknown>
  return { service: str(raw?.service) || 'base', status: str(raw?.status) }
}

export function baseInfo(raw: unknown): BaseInfo {
  const o = (raw && typeof raw === 'object' ? raw : {}) as Record<string, unknown>
  return { org: str(o.org), exists: Boolean(o.exists), bytes: num(o.bytes) }
}

export async function bases(t: Target): Promise<BaseInfo[]> {
  const raw = await call<unknown>(t, 'GET', '/v1/base/bases')
  const rows = Array.isArray(raw) ? raw : Array.isArray((raw as { data?: unknown })?.data) ? (raw as { data: unknown[] }).data : []
  return rows.map(baseInfo).filter((b) => b.org)
}

export async function baseOf(t: Target, org: string): Promise<BaseInfo> {
  return baseInfo(await call<unknown>(t, 'GET', `/v1/base/bases/${seg(org)}`))
}

export async function collections(t: Target): Promise<BaseCollection[]> {
  const raw = await call<unknown>(t, 'GET', '/v1/base/api/collections')
  const rows = Array.isArray(raw)
    ? raw
    : Array.isArray((raw as { items?: unknown })?.items)
      ? (raw as { items: unknown[] }).items
      : []
  return rows
    .map((item) => {
      const c = (item && typeof item === 'object' ? item : {}) as Record<string, unknown>
      return {
        id: str(c.id),
        name: str(c.name),
        type: str(c.type) || 'base',
        system: Boolean(c.system),
      }
    })
    .filter((c) => c.name)
}

/** Public-host Base API + Admin URLs for a live published site (HIP-0014). */
export function siteBaseEndpoints(liveUrl: string): { api: string; admin: string; realtime: string } | null {
  if (!liveUrl) return null
  try {
    const origin = new URL(liveUrl).origin
    return {
      api: `${origin}/v1/base`,
      admin: `${origin}/_/`,
      realtime: `${origin}/v1/realtime`,
    }
  } catch {
    return null
  }
}
