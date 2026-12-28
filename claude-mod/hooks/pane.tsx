// The CloDolt pane, beside the chat: the session's change and its agents'
// changes, each with its files, diffs and conflicts, and the operation log
// with undo. A person accepts an agent's change into the session's, works
// in it, or abandons it. What it draws is read by `refresh` into `$.state`:
// after every write the mod makes, and every 15 s while it is open, so
// edits made elsewhere (the web interface, another session) show too.
import { atom, read, update } from 'claude-code'
import type { Register } from 'claude-code'

import type { AgentChange, PaneChange, PaneConflict, PaneCounts, PaneFile, PaneOp, PaneSelection, PaneTests, PaneView } from '../types'
import { ask, current, fileOf, found, noProject, send, short, showStatus } from './client'
import type { $, EdnMap } from './client'
import { asList, asMap, asString, ednString, readEdn } from './edn'
import type { Edn } from './edn'

export const PANE = 'clodolt'

// Change a tag when its value's fields change; those of client.ts too.
const sessionChange = atom({ plugin: 'clodolt', key: 'change' } as const, null, { shape: 'change-1' })
const agentChanges = atom({ plugin: 'clodolt', key: 'agents' } as const, {}, { shape: 'agents-1' })
const paneView = atom({ plugin: 'clodolt', key: 'view' } as const, null, { shape: 'view-4' })
const paneSelection = atom({ plugin: 'clodolt', key: 'selection' } as const, {}, { shape: 'selection-1' })
const paneShown = atom({ plugin: 'clodolt', key: 'paneShown' } as const, true, { shape: 'shown-1' })

/** The most lines of one file's patch the pane keeps. */
const PATCH_LINES = 400
/** How long a run of tests is waited for. */
const TEST_WAIT = 480_000
/** The operations the pane lists. */
const OPS = 8

type On = Parameters<Register>[0]

/** A change as the pane shows it, read from the server. */
async function paneChange($: $, id: string, name: string): Promise<PaneChange> {
  const gone: PaneChange = {
    id, name, description: '', parent: '', isImmutable: false, isConflicted: false, files: [], conflicts: [], stale: [], against: [], isGone: true,
  }
  const q = `{:change/id ${ednString(id)}}`
  const r = await ask($, `{:changes {${q} ?c} :files/diffs {${q} ?fs}}`)
  if ('deny' in r) return gone
  const c = asMap(r.value['c'])
  if (!asString(c[':change/id'])) return gone
  const files: PaneFile[] = asList(r.value['fs']).map(asMap).map(f => {
    const d = fileOf(f)
    const lines = d.patch?.split('\n')
    return {
      path: d.path,
      status: ((asString(f[':diff/status']) ?? ':changed').slice(1) as PaneFile['status']),
      added: d.added,
      removed: d.removed,
      isBinary: d.isBinary,
      ...(lines
        ? { patch: lines.length > PATCH_LINES ? [...lines.slice(0, PATCH_LINES), `… ${lines.length - PATCH_LINES} more lines`].join('\n') : d.patch }
        : {}),
    }
  })
  const isConflicted = c[':change/conflicted?'] === true
  let conflicts: PaneConflict[] = []
  if (isConflicted) {
    const cs = await ask($, `{:conflicts {${q} ?cs}}`)
    if (!('deny' in cs)) conflicts = asList(cs.value['cs']).map(asMap).map(conflictOf)
  }
  // asked apart: a server not restarted since may not have it
  let stale: string[] = []
  const st = await ask($, `{:stale-uses {${q} ?st}}`)
  if (!('deny' in st)) stale = asList(st.value['st']).map(asMap).flatMap(staleOf)
  let against: string[] = []
  const vs = await ask($, `{:violations {${q} ?vs}}`)
  if (!('deny' in vs)) against = asList(vs.value['vs']).map(asMap).flatMap(againstOf)
  const ts = await ask($, `{:test-results {${q} ?t}}`)
  const tests = 'deny' in ts ? undefined : testsOf(ts.value['t'], running.has(id))
  return {
    id,
    name,
    ...(tests ? { tests } : {}),
    description: asString(c[':change/description']) ?? '',
    parent: asString(asList(c[':change/parents'])[0]) ?? '',
    isImmutable: c[':change/immutable?'] === true,
    isConflicted,
    files,
    conflicts,
    stale,
    against,
  }
}

/** The changes whose tests this pane had run and that are not over. */
const running = new Set<string>()

const PLATFORMS = ['clj', 'bb', 'cljs']

function numbers(counts: EdnMap): PaneCounts {
  const n = (k: string) => (typeof counts[k] === 'number' ? (counts[k] as number) : 0)
  return { passed: n(':passed'), failed: n(':failed'), unknown: n(':unknown') }
}

function testsOf(t: Edn | undefined, isRunning: boolean): PaneTests | undefined {
  if (t === null || t === undefined) return undefined
  const m = asMap(t)
  // only there when the tests run on several
  const by = asMap(m[':result/by-platform'] ?? {})
  const several = Object.keys(by).length > 0
  return {
    isRunning,
    ...(m[':result/passed?'] === undefined ? {} : { isPassed: m[':result/passed?'] === true }),
    ...numbers(asMap(m[':result/counts'])),
    platforms: PLATFORMS.filter(p => by[`:${p}`]).map(p => ({ name: p, ...numbers(asMap(by[`:${p}`])) })),
    failures: asList(m[':result/failed-tests'])
      .map(asMap)
      .map(f => (asString(f[':result/name']) ?? '') + (several ? ` (${String(f[':result/platform']).replace(/^:/, '')})` : '')),
  }
}

/** Runs those of a change's tests that are not known for its code. */
async function runTests($: $, c: PaneChange) {
  if (found.kind !== 'project' || running.has(c.id)) return
  running.add(c.id)
  const run = send($, found.name, `{:test-results {{:change/id ${ednString(c.id)} :result/run? true} ?t}}`, TEST_WAIT)
  // not waited for: a press is over long before a run may be
  void run
    .then(r => say($, 'deny' in r ? r.deny : `Tested ${short(c.id)}`))
    .finally(() => {
      running.delete(c.id)
      return refresh($)
    })
    .catch(() => undefined)
  await say($, `Testing ${short(c.id)}`)
  await refresh($)
}

function testsLine(t: PaneTests | undefined): string {
  if (!t) return 'not run here'
  if (t.isRunning) return 'running…'
  return t.platforms.length ? t.platforms.map(p => `${p.name}: ${countsLine(p)}`).join(' · ') : countsLine(t)
}

function countsLine(t: PaneCounts): string {
  const parts = [t.failed ? `${t.failed} failed` : '', `${t.passed} passed`, t.unknown ? `${t.unknown} to run` : '']
  return parts.filter(Boolean).join(', ')
}

/** A stale use, a line per thing used. */
function staleOf(s: EdnMap): string[] {
  return asList(s[':stale/uses']).map(asMap).map(u => {
    const what = asList(u[':affected/how']).map(String).includes(':arguments') ? 'arguments' : 'body'
    return `check ${asString(s[':stale/name']) ?? ''}: it uses ${asString(u[':affected/name']) ?? ''}, whose ${what} changed elsewhere`
  })
}

/** What a decision is against, a line per thing found. */
function againstOf(v: EdnMap): string[] {
  const name = asString(v[':violation/name']) ?? ''
  const error = asString(v[':violation/error'])
  if (error) return [`the rule of "${name}" does not run: ${error}`]
  return asList(v[':violation/found']).map(asMap).map(f => {
    const by = asList(f[':violation/with']).map(String).join(', ')
    return `${asString(f[':violation/item']) ?? ''} is against "${name}"${by ? `, by ${by}` : ''}`
  })
}

function conflictOf(c: EdnMap): PaneConflict {
  const subject = asMap(c[':conflict/subject'])
  const [k, v] = Object.entries(subject)[0] ?? ['', '']
  const labels = asMap(c[':conflict/labels'])
  return {
    id: asString(c[':conflict/id']) ?? '',
    kind: (asString(c[':conflict/kind']) ?? '').replace(/^:/, ''),
    subject: `${k.replace(/^:/, '').replace(/\/.*/, '')} ${String(asString(v as Edn) ?? '').slice(0, 8)}`.trim(),
    ours: asString(labels[':ours']) ?? 'ours',
    theirs: asString(labels[':theirs']) ?? 'theirs',
  }
}

function opOf(o: EdnMap): PaneOp {
  return {
    id: asString(o[':op/id']) ?? '',
    kind: (asString(o[':op/kind']) ?? '').replace(/^:/, ''),
    description: asString(o[':op/description']) ?? '',
    time: asString(o[':op/time']) ?? '',
  }
}

/** The log, newest first, with edits of one change by one user that follow
 * each other as one line: the newest, and how many came before it. */
function folded(ops: EdnMap[]): PaneOp[] {
  const out: { op: PaneOp; key: string; more: number }[] = []
  for (const o of ops) {
    const op = opOf(o)
    const change = asString(o[':op/change'])
    const key = op.kind === 'amend' && change ? `${change} ${asString(o[':op/user']) ?? ''}` : ''
    const last = out.at(-1)
    if (key && last?.key === key) last.more++
    else out.push({ op, key, more: 0 })
  }
  return out.map(({ op, more }) =>
    more ? { ...op, description: `${op.description} (+${more} edit${more > 1 ? 's' : ''} before)` } : op,
  )
}

/** Reads what the pane shows. */
async function read1($: $): Promise<PaneView> {
  if (found.kind !== 'project') return { project: '', at: Date.now(), changes: [], ops: [], error: noProject() }
  const project = found.name
  const session = await current($)
  const agents = Object.entries(await read($, agentChanges)).filter(
    ([, a]) => a.project === project && a.id !== session?.id,
  )
  const [changes, ops] = await Promise.all([
    Promise.all([
      ...(session ? [paneChange($, session.id, 'session')] : []),
      ...agents.map(([name, a]) => paneChange($, a.id, name)),
    ]),
    ask($, '{:operations ?ops}'),
  ])
  return {
    project,
    at: Date.now(),
    changes,
    ops: 'deny' in ops ? [] : folded(asList(ops.value['ops']).map(asMap)).slice(0, OPS),
    ...('deny' in ops ? { error: ops.deny } : {}),
  }
}

let refreshing: Promise<void> | null = null
let again = false

/** Reads the pane's view again; calls made while one runs make one more. */
export async function refresh($: $): Promise<void> {
  if (refreshing) {
    again = true
    return refreshing
  }
  refreshing = (async () => {
    do {
      again = false
      const view = await read1($)
      await update($, paneView, () => view)
    } while (again)
  })().finally(() => {
    refreshing = null
  })
  return refreshing
}

/** Tells the model of the main conversation what the person did. */
async function tell($: $, text: string) {
  await $.session.append({ message: { type: 'user', content: [{ type: 'text', text }] } })
}

async function say($: $, message: string) {
  await update($, paneSelection, s => ({ ...s, message }))
}

/** Takes an agent's change into the session's: folded into it when it was
 * made on it, else merged with it in a new change the session moves to. */
async function accept($: $, name: string) {
  const a: AgentChange | undefined = (await read($, agentChanges))[name]
  const s = await current($)
  if (!a || !s || found.kind !== 'project') return say($, 'Nothing to accept')
  let text: string
  if (a.parent === s.id) {
    const r = await send($, a.project, `{:operations {[nil {:op/kind :squash :op/change ${ednString(a.id)}}] ?operations}}`)
    if ('deny' in r) return say($, r.deny)
    text = `The work of agent ${name} (change ${a.id}) is now in the session's change ${s.id}.`
  } else {
    const r = await send(
      $,
      a.project,
      `{:changes {[nil {:change/parents [${ednString(s.id)} ${ednString(a.id)}] :change/description ${ednString(s.description)}}] ?changes}}`,
    )
    if ('deny' in r) return say($, r.deny)
    const id = asString(asMap(asMap(readEdn(r.result))['changes'])[':change/id']) ?? ''
    await update($, sessionChange, () => ({ project: a.project, id, description: s.description, isMade: true }))
    await showStatus($)
    text = `The session's change is now ${id}, the merge of ${s.id} and agent ${name}'s change ${a.id}: read and write in it.`
  }
  await update($, agentChanges, xs => Object.fromEntries(Object.entries(xs).filter(([n]) => n !== name)))
  await tell($, text)
  await say($, `Accepted ${name}`)
  await update($, paneSelection, sel => ({ ...sel, change: undefined, file: undefined }))
  await refresh($)
}

async function abandon($: $, name: string) {
  const a = (await read($, agentChanges))[name]
  if (!a) return
  const r = await send($, a.project, `{:changes {[{:change/id ${ednString(a.id)}} nil] ?changes}}`)
  if ('deny' in r && !/No change/.test(r.deny)) return say($, r.deny)
  await update($, agentChanges, xs => Object.fromEntries(Object.entries(xs).filter(([n]) => n !== name)))
  await say($, `Abandoned ${name}'s change ${short(a.id)}: undo brings it back`)
  await update($, paneSelection, sel => ({ ...sel, change: undefined, file: undefined }))
  await refresh($)
}

/** The session works in an agent's change from now on. */
async function workIn($: $, c: PaneChange) {
  if (found.kind !== 'project') return
  await update($, sessionChange, () => ({ project: found.kind === 'project' ? found.name : '', id: c.id, description: c.description, isMade: false }))
  await update($, agentChanges, xs => Object.fromEntries(Object.entries(xs).filter(([n]) => n !== c.name)))
  await showStatus($)
  await tell($, `The CloDolt change of this session is now ${c.id} (${c.description || 'no description'}): read and write in it.`)
  await say($, `Working in ${short(c.id)}`)
  await refresh($)
}

async function undo($: $) {
  if (found.kind !== 'project') return
  const r = await send($, found.name, '{:operations {[nil {:op/kind :undo}] ?operations}}')
  if ('deny' in r) return say($, r.deny)
  const op = asMap(asMap(readEdn(r.result))['operations'])
  await tell($, 'The person undid the last operation of the CloDolt project: read again what you rely on.')
  await say($, `Undone: ${asString(op[':op/description']) ?? 'the last operation'}`)
  await refresh($)
}

async function take($: $, c: PaneChange, k: PaneConflict, side: 'ours' | 'theirs') {
  if (found.kind !== 'project') return
  const r = await send(
    $,
    found.name,
    `{:conflicts {[{:change/id ${ednString(c.id)} :conflict/id #uuid ${ednString(k.id)}} {:conflict/take :${side}}] ?conflicts}}`,
  )
  if ('deny' in r) return say($, r.deny)
  await say($, `Took ${side === 'ours' ? k.ours : k.theirs} for ${k.subject}`)
  await refresh($)
}

/** Opens the pane, and keeps it open across reloads until the person closes it. */
export async function openPane($: $) {
  await update($, paneShown, () => true)
  const r = await $.ui.open({ id: PANE, title: 'CloDolt' })
  if (r.isPlaced) await refresh($)
  return r
}

function time(t: string): string {
  const d = new Date(t)
  return Number.isNaN(d.getTime()) ? '' : `${String(d.getHours()).padStart(2, '0')}:${String(d.getMinutes()).padStart(2, '0')}`
}

/** At the session's start: the pane opens unless the person closed it,
 * and follows edits made elsewhere while open. */
export async function startPane($: $) {
  if (found.kind === 'project' && (await read($, paneShown))) void openPane($).catch(() => undefined)
  $.clock.every(15_000, async () => {
    if (await read($, paneShown)) await refresh($).catch(() => undefined)
  })
}

export function registerPane(on: On) {
  on('ui.close', async ($, e, next) => {
    if (e.id === PANE && e.origin.kind === 'person') await update($, paneShown, () => false)
    return next(e)
  }).catch(($, e, next) => next(e))

  on('ui.render', { component: 'Pane', requestId: PANE }, async ($, e) => {
    const { Box, Text, Button, Markdown } = $.ui.resolve(e)
    const view = await read($, paneView)
    const sel: PaneSelection = await read($, paneSelection)
    if (!view) return <Text dimColor>Reading the project…</Text>
    if (!view.project) return <Text color="warning">{view.error ?? 'No project'}</Text>

    const picked = view.changes.find(c => c.id === sel.change) ?? view.changes[0]
    const file = picked?.files.find(f => f.path === sel.file)
    const pick = (change: string, f?: string) => update($, paneSelection, s => ({ ...s, change, file: f }))

    return (
      <Box flexDirection="column" gap={1}>
        <Box flexDirection="row" justifyContent="space-between">
          <Text bold>{view.project}</Text>
          <Button key="refresh" plain label="refresh" onPress={() => refresh($)} />
        </Box>

        <Box flexDirection="column">
          {view.changes.map(c => (
            <Button key={`c:${c.id}`} plain onPress={() => pick(c.id)}>
              {c.id === picked?.id ? '› ' : '  '}
              <Text bold={c.name === 'session'}>{c.name === 'session' ? 'session' : `agent ${c.name}`}</Text> {short(c.id)}{' '}
              {c.isGone ? <Text color="error">gone</Text> : c.description}{' '}
              <Text dimColor>
                {c.files.length} {c.files.length === 1 ? 'file' : 'files'}
              </Text>
              {c.isConflicted ? <Text color="warning"> conflicts</Text> : ''}
            </Button>
          ))}
        </Box>

        {picked && !picked.isGone && (
          <Box flexDirection="column">
            <Text bold wrap="truncate-end">
              {picked.description || '(no description)'}
            </Text>
            <Text dimColor>
              {picked.id} on {short(picked.parent)}
            </Text>
            <Box flexDirection="row" gap={1}>
              <Text color={picked.tests?.isPassed ? 'success' : picked.tests?.failed ? 'error' : undefined}>
                tests {testsLine(picked.tests)}
              </Text>
              {!!picked.tests?.unknown && !picked.tests.isRunning && <Button key={`test:${picked.id}`} label="test" onPress={() => runTests($, picked)} />}
            </Box>
            {picked.tests?.failures.map(f => (
              <Text key={`t:${f}`} color="error">{f}</Text>
            ))}
            {picked.name !== 'session' && (
              <Box flexDirection="row" gap={1}>
                <Button key={`accept:${picked.id}`} variant="primary" label="accept" onPress={() => accept($, picked.name)} />
                <Button key={`use:${picked.id}`} label="work in it" onPress={() => workIn($, picked)} />
                <Button key={`abandon:${picked.id}`} label="abandon" onPress={() => abandon($, picked.name)} />
              </Box>
            )}
            {picked.conflicts.map(k => (
              <Box key={`k:${k.id}`} flexDirection="row" gap={1}>
                <Text color="warning">
                  {k.kind} {k.subject}
                </Text>
                <Button key={`ours:${k.id}`} label={`take ${k.ours}`} onPress={() => take($, picked, k, 'ours')} />
                <Button key={`theirs:${k.id}`} label={`take ${k.theirs}`} onPress={() => take($, picked, k, 'theirs')} />
              </Box>
            ))}
            {picked.stale.map(s => (
              <Text key={`s:${s}`} color="warning">{s}</Text>
            ))}
            {picked.against.map(s => (
              <Text key={`v:${s}`} color="warning">{s}</Text>
            ))}
            {picked.files.length === 0 && <Text dimColor>No file changed yet.</Text>}
            {picked.files.map(f => (
              <Button key={`f:${picked.id}:${f.path}`} plain onPress={() => pick(picked.id, f.path === sel.file ? undefined : f.path)}>
                {f.path === file?.path ? '▾ ' : '▸ '}
                {f.path} <Text color="diffAdded">+{f.added}</Text> <Text color="diffRemoved">-{f.removed}</Text>
                {f.status === 'changed' ? '' : <Text dimColor> {f.status}</Text>}
                {f.isBinary ? <Text dimColor> binary</Text> : ''}
              </Button>
            ))}
            {file?.patch && <Markdown text={'```diff\n' + file.patch + '\n```'} />}
          </Box>
        )}

        <Box flexDirection="column">
          <Box flexDirection="row" justifyContent="space-between">
            <Text bold>Operations</Text>
            <Button key="undo" label="undo" onPress={() => undo($)} />
          </Box>
          {view.ops.map(o => (
            <Text wrap="truncate-end">
              <Text dimColor>{time(o.time)}</Text> {o.kind} {o.description}
            </Text>
          ))}
        </Box>

        {sel.message && <Text dimColor>{sel.message}</Text>}
      </Box>
    )
  })
}
