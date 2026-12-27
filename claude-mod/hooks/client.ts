// The mod's client of `clodolt serve`: where the project is, requests, and
// the changes the session and its agents work in. The hooks (register.ts)
// and the pane (pane.tsx) share it.
import { atom, read, update } from 'claude-code'
import type { EngineInterface, VcsStatusResult } from 'claude-code'

import type { AgentChange, SessionChange } from '../types'
import { unified } from './diff'
import { asList, asMap, asString, ednString, readEdn } from './edn'
import type { Edn } from './edn'

export type $ = EngineInterface
export type EdnMap = { [k: string]: Edn }

/** What the model reads at most of one answer; past it, a note to narrow. */
export const MAX_ANSWER = 60_000

/** Where the session's project is, as found at the session's start. */
export type Found =
  /** `isLinked`: the session's folder is a view of the project, a clone
   * whose files CloDolt reads and writes (`clodolt link`). */
  | { kind: 'project'; name: string; isLinked: boolean }
  /** `canImport`: no project holds the session's folder, which /clodolt
   * init imports (an empty one starts a new project). */
  | { kind: 'choose'; names: string[]; canImport: boolean }
  | { kind: 'down'; why: string }

export type Answer = { result: string } | { deny: string }

// Change the tag when SessionChange's fields change.
export const sessionChange = atom({ plugin: 'clodolt', key: 'change' } as const, null, { shape: 'change-1' })
// Subagents' changes, by the name each was isolated under.
export const agentChanges = atom({ plugin: 'clodolt', key: 'agents' } as const, {}, { shape: 'agents-1' })

/** The mod's options, as `register` received them, and what it found. */
export let server = 'http://127.0.0.1:8180'
export let configured = ''
export let baseBranch = 'main'
export let vcsMode = 'outside-git'
export let folder = ''
export let found: Found = { kind: 'down', why: 'not asked yet' }

export function notAnswering(why: string): string {
  return `clodolt serve is not answering at ${server} (${why}): /clodolt start starts it`
}

/** The schema's text, or why there is none. */
export async function schemaText($: $): Promise<{ text: string } | { why: string }> {
  try {
    const r = await $.http.fetch(`${server}/api/_schema`, { headers: { accept: 'application/edn' } })
    return r.ok ? { text: r.text } : { why: `HTTP ${r.status}` }
  } catch (err) {
    return { why: err instanceof Error ? err.message : String(err) }
  }
}

/** The projects the schema holds: the keys under :projects. */
export function projectsOf(schema: string): string[] {
  return [...schema.matchAll(/\[:([a-z][a-z0-9_-]*) \[:map \{:closed true\} \[:project /g)].map(m => m[1]!)
}

/** The projects of the registry and the directories they live in, when
 * the caller is the server's admin. */
async function directories($: $): Promise<{ name: string; directory: string }[]> {
  try {
    const r = await $.http.fetch(`${server}/api`, {
      method: 'POST',
      headers: { 'content-type': 'application/edn', accept: 'application/edn' },
      body: '{:pattern {:registry ?rs}}',
    })
    if (!r.ok) return []
    return asList(asMap(readEdn(r.text))['rs'])
      .map(asMap)
      .filter(p => p[':project/deleted?'] !== true && asString(p[':project/directory']))
      .map(p => ({ name: asString(p[':project/name']) ?? '', directory: asString(p[':project/directory']) ?? '' }))
  } catch {
    return []
  }
}

/** Whether `dir` holds a Clojure project. */
export async function isClojureFolder($: $, dir: string): Promise<boolean> {
  if (!dir) return false
  for (const f of ['deps.edn', 'project.clj', 'shadow-cljs.edn', 'bb.edn'])
    if (await $.fs.exists(`${dir}/${f}`)) return true
  return false
}

/** Whether `dir` may become a project: any folder but the root and home. */
export async function isImportable($: $, dir: string): Promise<boolean> {
  return dir !== '' && dir !== '/' && dir !== (await $.env.get('HOME'))
}

/** Whether the session's folder is a view CloDolt reads and writes. */
async function isLinked($: $): Promise<boolean> {
  return folder !== '' && (await $.fs.exists(`${folder}/.clodolt/working-copy.edn`))
}

/** Where the session's project is, asking the server: the one the options
 * name, else the one living in the session's folder. */
export async function find($: $): Promise<Found> {
  const s = await schemaText($)
  if (!('text' in s)) return { kind: 'down', why: s.why }
  const names = projectsOf(s.text)
  if (configured) return { kind: 'project', name: configured, isLinked: await isLinked($) }
  const here = (await directories($)).find(p => folder === p.directory || folder.startsWith(`${p.directory}/`))
  if (here && names.includes(here.name)) return { kind: 'project', name: here.name, isLinked: await isLinked($) }
  return { kind: 'choose', names, canImport: await isImportable($, folder) }
}

/** Why there is no project to work in. */
export function noProject(): string {
  if (found.kind === 'choose')
    return found.canImport
      ? 'This folder is not in CloDolt yet: /clodolt init imports it'
      : `No project lives in this folder: name one as \`project\` (${found.names.join(', ') || 'none visible'}), ` +
          "or set it in the clodolt mod's options"
  return found.kind === 'down' ? notAnswering(found.why) : ''
}

/** The project a call works in: its own, or the session's. */
export function projectFor(asked: unknown): string | { deny: string } {
  if (typeof asked === 'string' && asked) return asked
  if (found.kind === 'project') return found.name
  return { deny: noProject() }
}

/** Sends `pattern`, EDN inside project `project`, as one request. */
export async function send($: $, project: string, pattern: string, timeoutMs = 300_000): Promise<Answer> {
  const body = `{:pattern {:projects {:${project} ${pattern}}}}`
  let r
  try {
    r = await $.http.fetch(`${server}/api`, {
      method: 'POST',
      headers: { 'content-type': 'application/edn', accept: 'application/edn' },
      body,
      timeoutMs,
    })
  } catch (err) {
    const why = err instanceof Error ? err.message : String(err)
    if (/MiB|too large|exceed/i.test(why))
      return { deny: `The answer is over 4 MiB: bind fewer entities or attributes. (${why})` }
    found = { kind: 'down', why }
    await showStatus($)
    return { deny: notAnswering(why) }
  }
  if (found.kind === 'down') {
    found = await find($)
    await showStatus($)
  }
  if (!r.ok) return { deny: r.text || `HTTP ${r.status}` }
  return { result: r.text }
}

/** A pattern's bindings, read: `pattern` inside the session's project. */
export async function ask($: $, pattern: string): Promise<{ value: EdnMap } | { deny: string }> {
  if (found.kind !== 'project') return { deny: noProject() }
  const r = await send($, found.name, pattern)
  if ('deny' in r) return r
  return { value: asMap(readEdn(r.result)) }
}

/** The change entity a lookup names, or why there is none. */
export async function changeAt($: $, query: string): Promise<{ value: EdnMap } | { deny: string }> {
  const r = await ask($, `{:changes {${query} ?c}}`)
  if ('deny' in r) return r
  const c = asMap(r.value['c'])
  return asString(c[':change/id']) ? { value: c } : { deny: `No change ${query}` }
}

export function sessionOf(c: EdnMap, isMade: boolean): SessionChange {
  return {
    project: found.kind === 'project' ? found.name : '',
    id: asString(c[':change/id']) ?? '',
    description: asString(c[':change/description']) ?? '',
    isMade,
  }
}

/** Makes a change on `parent` (a change id), described `description`. */
export async function makeChange($: $, parent: string, description: string): Promise<SessionChange | { deny: string }> {
  if (found.kind !== 'project') return { deny: noProject() }
  const r = await send(
    $,
    found.name,
    `{:changes {[nil {:change/parents [${ednString(parent)}] :change/description ${ednString(description)}}] ?changes}}`,
  )
  if ('deny' in r) return r
  return sessionOf(asMap(asMap(readEdn(r.result))['changes']), true)
}

/** The session's change: the one kept, else a new one on the base branch. */
let making: Promise<SessionChange | null> | null = null

export async function current($: $): Promise<SessionChange | null> {
  if (found.kind !== 'project') return null
  const kept = await read($, sessionChange)
  if (kept && kept.project === found.name) return kept
  // one change is made, however many ask at once
  making ??= (async () => {
    const base = await changeAt($, `{:branch/name ${ednString(baseBranch)}}`)
    if ('deny' in base) return null
    const made = await makeChange($, asString(base.value[':change/id'])!, 'Claude Code session')
    if ('deny' in made) return null
    await update($, sessionChange, () => made)
    return made
  })().finally(() => {
    making = null
  })
  return making
}

export const short = (id: string) => id.slice(0, 12)

export async function showStatus($: $) {
  if (found.kind !== 'project') {
    $.ui.status(
      found.kind === 'choose'
        ? found.canImport
          ? 'clodolt · not imported: /clodolt init'
          : 'clodolt · no project here'
        : 'clodolt · not answering: /clodolt start',
    )
    return
  }
  const c = await read($, sessionChange)
  const what =
    c && c.project === found.name ? ` · ${short(c.id)}${c.description ? ` ${c.description.slice(0, 40)}` : ''}` : ''
  $.ui.status(`clodolt · ${found.name}${what}`)
}

/** Whether a change holds work: its diff has entries; null when unknown. */
export async function holdsWork($: $, id: string): Promise<boolean | null> {
  const r = await ask($, `{:diffs {{:change/id ${ednString(id)}} {:diff/entries ?es}}}`)
  if ('deny' in r) return null
  return asList(r.value['es']).length > 0
}

/** The files a change changed, as /diff shows them: from its parent, or
 * from the base branch's change. */
export type FileDiffs = { base: string; files: ReturnType<typeof fileOf>[] } | { unknown: string }

export function fileOf(f: EdnMap, isStatOnly?: boolean) {
  const isBinary = f[':file/binary?'] === true
  const d = isBinary ? { patch: '', added: 0, removed: 0 } : unified(asString(f[':text/old']), asString(f[':text/new']))
  return {
    path: asString(f[':file/path']) ?? '',
    renamedFrom: null,
    added: d.added,
    removed: d.removed,
    isBinary,
    isUntracked: false,
    ...(!isStatOnly && !isBinary && d.patch ? { patch: d.patch } : {}),
  }
}

export async function fileDiffs(
  $: $,
  id: string,
  from: 'parent' | 'base',
  paths?: readonly string[],
  isStatOnly?: boolean,
): Promise<FileDiffs> {
  let baseKey = ''
  let label = 'its parent'
  if (from === 'base') {
    const b = await changeAt($, `{:branch/name ${ednString(baseBranch)}}`)
    if ('deny' in b) return { unknown: b.deny }
    baseKey = ` :diff/base ${ednString(asString(b.value[':change/id'])!)}`
    label = baseBranch
  }
  const r = await ask($, `{:files/diffs {{:change/id ${ednString(id)}${baseKey}} ?fs}}`)
  if ('deny' in r) return { unknown: r.deny }
  const keep = (p: string) => !paths || paths.some(x => p === x || p.startsWith(x.endsWith('/') ? x : `${x}/`))
  const files = asList(r.value['fs'])
    .map(asMap)
    .filter(f => keep(asString(f[':file/path']) ?? ''))
    .map(f => fileOf(f, isStatOnly))
  return { base: `${label} (CloDolt change ${short(id)})`, files }
}

/** What a change holds, as `vcs.status` answers it: its files, by state. */
export async function statusOf($: $, id: string): Promise<VcsStatusResult> {
  const r = await ask($, `{:files/diffs {{:change/id ${ednString(id)}} ?fs}}`)
  if ('deny' in r) return /^No change/.test(r.deny) ? { changes: [], unpublished: 0 } : { unknown: r.deny }
  const states = { ':added': 'added', ':removed': 'deleted', ':changed': 'modified' } as const
  const changes = asList(r.value['fs']).map(asMap).map(f => ({
    path: asString(f[':file/path']) ?? '',
    state: states[(asString(f[':diff/status']) ?? ':changed') as keyof typeof states] ?? 'modified',
  }))
  // work no file shows (rare): keep it all the same
  if (changes.length === 0 && (await holdsWork($, id))) return { unknown: `change ${short(id)} holds work no file shows` }
  return { changes, unpublished: 0, revision: id }
}

/** The change subagent `agentId` works in, if the mod isolated it. */
export async function agentChange($: $, agentId: string | undefined): Promise<[string, AgentChange] | undefined> {
  if (!agentId) return undefined
  const all = await read($, agentChanges)
  return Object.entries(all).find(([, a]) => a.agentId === agentId)
}

/** Takes the mod's options, as `register` received them. */
export function configure(options: { [k: string]: unknown }) {
  server = String(options.server || 'http://127.0.0.1:8080').replace(/\/+$/, '')
  configured = String(options.project || '')
  baseBranch = String(options.base || 'main')
  vcsMode = String(options.vcs || 'outside-git')
}

/** The session's folder, as it started. */
export function setFolder(path: string) {
  folder = path
}

/** Asks the server again where the project is. */
export async function refind($: $): Promise<Found> {
  found = await find($)
  return found
}
