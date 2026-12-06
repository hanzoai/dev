import { SizableText, XStack, YStack } from '@hanzo/gui'
import { useI18n } from '@hanzo/i18n/react'
import { Button } from '@hanzo/ui'
import { useState } from 'react'

import type { Box } from './api/sandbox.ts'
import type { ShellLine } from './api/turn.ts'
import { Door } from './door.tsx'
import { RING } from './pane.ts'

function safeHttpsTerminal(url: string): string {
  const trimmed = url.trim()
  if (!trimmed.startsWith('https://')) return ''
  try {
    const parsed = new URL(trimmed)
    return parsed.protocol === 'https:' ? parsed.toString() : ''
  } catch {
    return ''
  }
}

export function Terminal({
  id,
  sandbox,
  terminalUrl = '',
  hostName = '',
  held,
  lines,
  live,
  failed,
  refused,
  retry,
  onRetry,
}: {
  id: string
  sandbox: string
  terminalUrl?: string
  hostName?: string
  held: Box['state'] | ''
  lines: ShellLine[]
  live: boolean
  failed: string
  refused: string
  retry: string
  onRetry: () => void
  devMode?: boolean
}) {
  const { t } = useI18n()
  const machineShellUrl = safeHttpsTerminal(terminalUrl)
  const sandboxReachable = Boolean(sandbox) && held === 'running'
  const reachable = sandboxReachable || Boolean(machineShellUrl)
  const [log, setLog] = useState(() => !machineShellUrl)
  const showShell = reachable && !log

  return (
    <YStack flex={1} minH={0} bg="$background">
      <XStack px="$2" py="$1.5" gap="$1" rowGap="$1" flexWrap="wrap" borderBottomWidth={1} borderColor="$borderColor" items="center">
        {reachable ? (
          <XStack
            render="button"
            aria-label={t('Shell')}
            aria-pressed={showShell}
            onPress={() => setLog(false)}
            px="$2.5"
            py="$1"
            minH={30}
            items="center"
            focusVisibleStyle={RING}
          >
            <SizableText size="$1" color={showShell ? '$ink' : '$soft'}>
              {t('Shell')}
            </SizableText>
          </XStack>
        ) : null}
        <XStack
          render="button"
          aria-label={t('Agent log')}
          aria-pressed={!showShell}
          onPress={() => setLog(true)}
          px="$2.5"
          py="$1"
          minH={30}
          items="center"
          focusVisibleStyle={RING}
        >
          <SizableText size="$1" color={showShell ? '$soft' : '$ink'}>
            {t('Agent log')}
          </SizableText>
        </XStack>
      </XStack>
      {showShell ? (
        machineShellUrl ? (
          <iframe
            src={machineShellUrl}
            title={hostName ? `${t('Shell')} · ${hostName}` : t('Shell')}
            allow="clipboard-read; clipboard-write"
            style={{ border: 0, width: '100%', height: '100%', flex: 1, background: '#000' }}
          />
        ) : (
          <Door which="terminal" sandbox={sandbox} held={held} session={`run-${id.replace(/^sess_/, '').slice(0, 12)}`} />
        )
      ) : (
        <Log
          lines={lines}
          prompt={hostName || 'workspace'}
          live={live}
          failed={failed}
          refused={refused}
          retry={retry}
          onRetry={onRetry}
        />
      )}
    </YStack>
  )
}

function Log({
  lines,
  prompt,
  live,
  failed,
  refused,
  retry,
  onRetry,
}: {
  lines: ShellLine[]
  prompt: string
  live: boolean
  failed: string
  refused: string
  retry: string
  onRetry: () => void
}) {
  const { t } = useI18n()
  const idle = lines.length === 0 && !live
  return (
    <YStack flex={1} minH={0}>
      <YStack flex={1} minH={0} overflow="scroll" px="$3" py="$3" gap="$1">
        {idle ? (
          <YStack flex={1} items="center" justify="center" gap="$3" py="$8">
            <SizableText size="$2" color="$soft" text="center">
              {refused || (failed ? t('This session stopped before its first command: {reason}', { reason: failed }) : t('This session finished without writing a command.'))}
            </SizableText>
            {refused ? (
              <Button size="sm" variant="outline" onPress={onRetry}>
                {retry}
              </Button>
            ) : null}
          </YStack>
        ) : (
          lines.map((line, i) =>
            line.role === 'cmd' ? (
              <XStack key={i} gap="$2">
                <SizableText size="$1" color="$soft" fontFamily="$mono" $platform-web={{ whiteSpace: 'pre' }}>
                  {`${prompt} $`}
                </SizableText>
                <SizableText flex={1} size="$1" color="$ink" fontFamily="$mono" $platform-web={{ whiteSpace: 'pre' }}>
                  {line.text}
                </SizableText>
              </XStack>
            ) : (
              <SizableText key={i} size="$1" color="$ink" fontFamily="$mono" $platform-web={{ whiteSpace: 'pre-wrap', wordBreak: 'break-word' }}>
                {line.text}
              </SizableText>
            ),
          )
        )}
        {live ? (
          <XStack gap="$2" items="center">
            <SizableText size="$1" color="$soft" fontFamily="$mono" $platform-web={{ whiteSpace: 'pre' }}>
              {`${prompt} $`}
            </SizableText>
            <YStack width={7} height={14} bg="$ink" />
          </XStack>
        ) : null}
      </YStack>
      <XStack px="$3" py="$2" borderTopWidth={1} borderColor="$borderColor">
        <SizableText size="$1" color="$soft">
          {t('Commands appear here as the run writes them.')}
        </SizableText>
      </XStack>
    </YStack>
  )
}
