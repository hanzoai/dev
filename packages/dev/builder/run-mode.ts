import type { Session } from './api/sessions.ts'

/**
 * True when a session is held by the cloud sandbox coding service (which pauses by
 * parking branch state and resumes by spawning a follow-up turn), and false when a
 * session runs on a linked machine / CLI process (`hanzo dev`, `hanzo run`, `hanzo link`,
 * `hanzo serve`, `hanzo engine serve`, `hanzo bot`) that drains `/control` directly.
 */
export function isSandboxHeld(
  record: Pick<Session, 'environment' | 'sandbox' | 'host' | 'kind'> | null | undefined,
): boolean {
  if (!record) return false
  if (record.environment === 'sandbox' || Boolean(record.sandbox)) return true
  if (record.environment && record.environment !== 'sandbox') return false
  if (record.host) return false
  return record.kind === 'coding'
}

/**
 * Bucket a session for mission-control sorting (`working` -> `waiting` -> `done`),
 * surfacing blocked/paused agents ("Waiting on you") directly beneath active processes.
 */
export type SessionBucket = 'working' | 'waiting' | 'done'

export function sessionBucket(status: string): SessionBucket {
  if (status === 'running') return 'working'
  if (status === 'paused') return 'waiting'
  return 'done'
}

export function formatSessionLabel(
  s: Pick<Session, 'title' | 'host'>,
  fallback: string,
): string {
  const base = s.title || fallback
  return s.host ? `${base} · ${s.host}` : base
}
