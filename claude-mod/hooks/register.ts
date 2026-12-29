// CloDolt for Claude Code (docs/ai.md): the API's verbs as the model's
// tools, a change the session works in, slash commands over it, /diff, a
// section of the system prompt that teaches them, and a status line. The
// mod holds no logic the API lacks: each call is a request to
// `clodolt serve`, its answer the API's own, as EDN.
import { atom, read, update } from 'claude-code'
import type { Register, VcsDiffResult, VcsIsolateResult, VcsReleaseResult, VcsStatusResult } from 'claude-code'

import type { AgentChange, SessionChange } from '../types'
import {
  agentChange,
  baseBranch,
  changeAt,
  configure,
  current,
  fileDiffs,
  folder,
  found,
  isClojureFolder,
  holdsWork,
  makeChange,
  MAX_ANSWER,
  noProject,
  notAnswering,
  projectFor,
  refind,
  schemaText,
  send,
  server,
  sessionOf,
  setFolder,
  short,
  showStatus,
  statusOf,
  vcsMode,
} from './client'
import type { $, Answer } from './client'
import { exportChange, init, link, syncFolder } from './clone'
import { asMap, asString, ednString, readEdn } from './edn'
import { configureManage, managesServers, startServers, stopServers } from './manage'
import { openPane, refresh, registerPane, startPane } from './pane'

// The same values as client.ts's: each file that reads or writes one
// names it itself. Change the tags there and here together.
const sessionChange = atom({ plugin: 'clodolt', key: 'change' } as const, null, { shape: 'change-1' })
const agentChanges = atom({ plugin: 'clodolt', key: 'agents' } as const, {}, { shape: 'agents-1' })
/** /clodolt's answers. */
async function command($: $, args: string): Promise<{ text: string; context?: string[] }> {
  const verb = args.trim().split(/\s+/)[0] ?? ''
  const arg = args.trim().slice(verb.length).trim()
  // what needs no project, or makes one
  switch (verb) {
    case 'start': {
      const s = await startServers($)
      await refind($)
      if (found.kind === 'project') await current($)
      await showStatus($)
      return { text: 'why' in s ? s.why : `CloDolt answers at ${server}` }
    }
    case 'stop': {
      const text = await stopServers($)
      await refind($)
      await showStatus($)
      return { text }
    }
    case 'init': {
      $.ui.status('clodolt · importing…')
      const r = await init($, arg)
      if (found.kind === 'project') await current($)
      await showStatus($)
      return { text: r.text, ...(r.context ? { context: r.context } : {}) }
    }
  }
  if (found.kind === 'down') await refind($)
  if (found.kind !== 'project') return { text: noProject() }
  const project = found.name
  const tell = (c: SessionChange) => [
    `The CloDolt change of this session is now ${c.id} (${c.description || 'no description'}): read and write in it.`,
  ]
  switch (verb) {
    case '':
    case 'status': {
      const c = await current($)
      if (!c) return { text: `No change: is there a branch ${baseBranch}?` }
      const work = await holdsWork($, c.id)
      const d = await fileDiffs($, c.id, 'parent', undefined, true)
      const files = 'unknown' in d ? '' : d.files.map(f => `  ${f.path} +${f.added} -${f.removed}`).join('\n')
      return {
        text:
          `${project} · change ${c.id}\n${c.description || '(no description)'}\n` +
          (work ? `Files it changes:\n${files || '  (none as text)'}` : 'It holds no work yet.'),
      }
    }
    case 'use': {
      if (!arg) return { text: 'Usage: /clodolt use <change id or branch>' }
      let found1 = await changeAt($, `{:change/id ${ednString(arg)}}`)
      if ('deny' in found1) found1 = await changeAt($, `{:branch/name ${ednString(arg)}}`)
      if ('deny' in found1) return { text: `No change or branch ${arg}` }
      const c = found1.value
      if (c[':change/immutable?'] === true)
        return { text: `${short(asString(c[':change/id'])!)} is immutable: /clodolt new starts a change on it` }
      const s = sessionOf(c, false)
      await update($, sessionChange, () => s)
      await showStatus($)
      return { text: `Working in ${s.id}`, context: tell(s) }
    }
    case 'new': {
      const at = await current($)
      if (!at) return { text: 'No change to start from' }
      const made = await makeChange($, at.id, arg || 'Claude Code session')
      if ('deny' in made) return { text: made.deny }
      await update($, sessionChange, () => made)
      await showStatus($)
      return { text: `Working in ${made.id}, on ${short(at.id)}`, context: tell(made) }
    }
    case 'describe': {
      const c = await current($)
      if (!c) return { text: 'No change' }
      if (!arg) return { text: 'Usage: /clodolt describe <text>' }
      const r = await send($, project, `{:changes {[{:change/id ${ednString(c.id)}} {:change/description ${ednString(arg)}}] ?changes}}`)
      if ('deny' in r) return { text: r.deny }
      await update($, sessionChange, () => ({ ...c, description: arg }))
      await showStatus($)
      return { text: `Described ${short(c.id)}: ${arg}` }
    }
    case 'undo': {
      const r = await send($, project, '{:operations {[nil {:op/kind :undo}] ?operations}}')
      if ('deny' in r) return { text: r.deny }
      const op = asMap(asMap(readEdn(r.result))['operations'])
      return {
        text: `Undone: ${asString(op[':op/description']) ?? 'the last operation'}`,
        context: ['The last operation of the CloDolt project was undone: read again what you rely on.'],
      }
    }
    case 'diff': {
      const c = await current($)
      if (!c) return { text: 'No change' }
      const d = await fileDiffs($, c.id, arg === 'base' ? 'base' : 'parent')
      if ('unknown' in d) return { text: d.unknown }
      if (d.files.length === 0) return { text: `No file changed from ${d.base}` }
      return {
        text: d.files
          .map(f => `${f.path} +${f.added} -${f.removed}${f.isBinary ? ' (binary)' : ''}${f.patch ? `\n${f.patch}` : ''}`)
          .join('\n\n'),
      }
    }
    case 'link': {
      const r = await link($)
      return { text: r.text }
    }
    case 'export': {
      const r = await exportChange($)
      return {
        text: r.text,
        ...(r.ok ? { context: ['The CloDolt change was written into the files of this folder.'] } : {}),
      }
    }
    case 'sync': {
      const r = await syncFolder($)
      return {
        text: r.text,
        ...(r.ok ? { context: ['What was done in the folder is now in the CloDolt change: read again what you rely on.'] } : {}),
      }
    }
    default:
      return { text: `Usage: /clodolt ${USAGE}` }
  }
}

/** How long one request waits for a test run, within a fetch's ten minutes. */
const TEST_WAIT = 480_000

/** How long an evaluation is waited for: the server stops one after two minutes, once it has its turn. */
/** What can run a project's code (`:eval/platform`). */
const PLATFORMS = ['clj', 'bb', 'cljs']
const EVAL_WAIT = 480_000

const USAGE =
  '[status | init [name] | export | sync | link | use <change or branch> | new [description] | describe <text> | undo | diff [base] | pane | start | stop]'

/** The files the graph holds: Clojure's. */
const GRAPH_FILE = /\.(clj|cljc|cljs|edn)$/

export const register: Register = (on, options) => {
  configure(options)
  configureManage(options, server)

  on('session.start', async ($, e, next) => {
    const started = await next(e)
    setFolder(e.cwd)
    await refind($)
    const ours = (await isClojureFolder($, e.cwd)) || (await $.fs.exists(`${e.cwd}/.clodolt/working-copy.edn`))
    if (found.kind === 'down' && managesServers() && ours) {
      // the servers start in the background: the session does not wait
      $.ui.status('clodolt · starting…')
      void (async () => {
        await startServers($)
        const now = await refind($)
        if (now.kind === 'project') await current($)
        await showStatus($)
        await refresh($).catch(() => undefined)
      })().catch(() => undefined)
    } else {
      if (found.kind === 'project') await current($)
      await showStatus($)
    }
    await startPane($)

    await $.command.register({
      name: 'clodolt',
      description: 'CloDolt: import this folder, export to it, sync from it, the change this session works in, the servers',
      argumentHint: USAGE,
    })
    await $.tool.register({
      name: 'schema',
      title: 'CloDolt schema',
      description:
        "The CloDolt API's schema as the server answers it (EDN, Malli): every project you hold a role in, " +
        'its collections, the shapes of their entities and nodes, and the writes each collection takes.',
      inputSchema: { type: 'object', properties: {} },
      isDeferred: false,
      isReadOnly: true,
    })
    await $.tool.register({
      name: 'pull',
      title: 'CloDolt pull',
      description:
        'Reads the project with a lasagna pattern, EDN, written inside the project: ' +
        '{:vars {{:change/id c :var/ns "a.b" :var/name "f"} ?v}}, ' +
        '{:definitions {{:change/id c :definition/id id} {:definition/code ?code}}}. ' +
        'Answers the bindings, EDN. See the CloDolt section of the system prompt.',
      inputSchema: {
        type: 'object',
        properties: {
          pattern: { type: 'string', description: 'The pattern, EDN, inside the project' },
          project: { type: 'string', description: "Another project than the session's" },
        },
        required: ['pattern'],
      },
      isDeferred: false,
      isReadOnly: true,
    })
    await $.tool.register({
      name: 'export',
      title: 'CloDolt export',
      description:
        "Writes your change into this folder's files, a view of the project: only the files it made differ. For what " +
        'reads files (a build, an editor, git where the folder is also a Git clone); not needed to keep or deliver the ' +
        'work, which CloDolt holds. Refused while the folder holds edits not synced.',
      inputSchema: { type: 'object', properties: {} },
      isDeferred: false,
    })
    await $.tool.register({
      name: 'sync',
      title: 'CloDolt sync',
      description:
        'Reads what was done in this folder (an edit of a file that is no Clojure code, a git pull) into the change ' +
        'the folder is a view of, renames inferred, as one operation.',
      inputSchema: { type: 'object', properties: {} },
      isDeferred: false,
    })
    await $.tool.register({
      name: 'test',
      title: 'CloDolt test',
      description:
        "Runs those of a change's tests whose code differs from when they last ran, and answers for all, EDN: " +
        ':result/passed?, :result/counts (:passed :failed :kept :unknown :left) and :result/failed-tests, each with what failed, ' +
        'in the lines of its definition. Each runs on every platform the project declares (:platforms: clj, bb, cljs), counted apart in ' +
        ':result/by-platform when there are several. A test is a deftest, or a definition with examples in its metadata. Seconds after an ' +
        "edit: run it after each. Tests that ask the world (files, processes) are :left: `command` runs the project's own test " +
        'command, all tests or `namespaces`, slowly, and answers :test/passed?, :test/failures and :test/output.',
      inputSchema: {
        type: 'object',
        properties: {
          change: { type: 'string', description: 'The change, by id or a unique prefix; yours by default' },
          only: { type: 'array', items: { type: 'string' }, description: 'The tests to run, by full name ("a.b-test/adds"); all by default' },
          platform: { type: 'string', enum: PLATFORMS, description: 'Only on this one: clj, the JVM; bb, babashka; or cljs, ClojureScript in Node; on all the project is for by default' },
          command: { type: 'boolean', description: "Run the project's test command instead: for what tests with files, databases or processes" },
          namespaces: { type: 'array', items: { type: 'string' }, description: 'With the command, the test namespaces to run; all by default' },
          project: { type: 'string', description: "Another project than the session's" },
        },
      },
      isDeferred: false,
    })
    await $.tool.register({
      name: 'eval',
      title: 'CloDolt eval',
      description:
        "Evaluates Clojure code in a namespace of a change, its code loaded from the graph as it is now, and answers, EDN: " +
        ':eval/value, printed as one form, and :eval/out. A value too big has marks where something is left out, #clodolt/more {:from 2 :of 214}: ' +
        'evaluate again with a `pattern` that has a variable there. Or :eval/failed, the definitions that do not load (name, line in its text, message), ' +
        ':eval/thrown, with the definitions it came through, or :eval/refused. Nothing can be defined by it: write that to ' +
        'the graph, then evaluate. No call depends on one before. Without `code` it only loads: does the change compile?',
      inputSchema: {
        type: 'object',
        properties: {
          code: { type: 'string', description: 'The code; private vars and aliases of the namespace are at hand' },
          pattern: { type: 'string', description: 'What to take of the value, a lasagna pattern shaped as it is; answers a map of its variables. {:owners [{:name "a" :vars [?_ ?_ ?more*]} ?_*]}; in a sequence, or a map as its entries, (?_ :skip 200) (?x* :take 50) ?_*' },
          ns: { type: 'string', description: 'The namespace it is evaluated in; without code, the one to load (all by default)' },
          change: { type: 'string', description: 'The change, by id or a unique prefix; yours by default' },
          platform: { type: 'string', enum: PLATFORMS, description: 'What runs it, taking its branches of reader conditionals: clj, Clojure on the JVM, by default; bb, babashka; or cljs, ClojureScript in Node, which has no page (js/document) and takes some seconds' },
          fresh: { type: 'boolean', description: 'In a new process: when code run before may have left something outside the project, as in a library' },
          project: { type: 'string', description: "Another project than the session's" },
        },
      },
      isDeferred: false,
    })
    await $.tool.register({
      name: 'write',
      title: 'CloDolt write',
      description:
        "Writes the project, as one operation of its log. A step of work is `effects`, all it takes, in order, with `why`: " +
        '[[:definitions {:change/id c :definition/id id} {:definition/code "(defn f [x] x)"}] ' +
        '[:definitions nil {:change/id c :definition/file "src/a/b.clj" :definition/code "(defn g [] 1)"}]], ' +
        'each [collection query value]: query nil creates, value nil deletes. All are done or none. Answers the operation, or the ' +
        'refusal, which effect it is about and what to fix. A single write whose answer you need is `write` instead: ' +
        '{collection {[query value] ?x}}, ?x the entity written.',
      inputSchema: {
        type: 'object',
        properties: {
          effects: { type: 'string', description: 'The effects of one step of work, an EDN vector of [collection query value]' },
          why: { type: 'string', description: "With effects: what the step is for, a line of the project's log" },
          write: { type: 'string', description: 'In place of effects: one write, EDN, inside the project' },
          project: { type: 'string', description: "Another project than the session's" },
        },
      },
      isDeferred: false,
    })
    return started
  })

  on('session.end', async ($, e, next) => {
    // a change this session made and left empty is not kept
    const c = await read($, sessionChange)
    if (c && c.isMade && found.kind === 'project' && c.project === found.name && (await holdsWork($, c.id)) === false) {
      await send($, c.project, `{:changes {[{:change/id ${ednString(c.id)}} nil] ?changes}}`)
      await update($, sessionChange, () => null)
    }
    return next(e)
  })

  on('command.run', { command: 'clodolt' }, async ($, e) => {
    if (e.args.trim() === 'pane') {
      const r = await openPane($)
      return { text: r.isPlaced ? 'The CloDolt pane is open' : `No pane here: ${r.reason}` }
    }
    const answer = await command($, e.args)
    void refresh($).catch(() => undefined)
    return answer
  })

  registerPane(on)

  on('tool.run', { tool: 'mcp__clodolt__schema' }, async $ => {
    const s = await schemaText($)
    if (!('text' in s)) return { deny: notAnswering(s.why) }
    return { result: s.text }
  }).catch(() => ({ deny: 'The clodolt mod failed answering this call' }))

  on('tool.run', { tool: 'mcp__clodolt__pull' }, async ($, e) => {
    const input = e as unknown as { pattern?: unknown; project?: unknown }
    const p = projectFor(input.project)
    if (typeof p !== 'string') return p
    if (typeof input.pattern !== 'string' || !input.pattern.trim()) return { deny: 'A pattern is needed' }
    return cut(await send($, p, input.pattern))
  }).catch(() => ({ deny: 'The clodolt mod failed answering this call' }))

  on('tool.run', { tool: 'mcp__clodolt__export' }, async $ => {
    const r = await exportChange($)
    return r.ok ? { result: r.text } : { deny: r.text }
  }).catch(() => ({ deny: 'The clodolt mod failed answering this call' }))

  on('tool.run', { tool: 'mcp__clodolt__sync' }, async $ => {
    const r = await syncFolder($)
    void refresh($).catch(() => undefined)
    return r.ok ? { result: r.text } : { deny: r.text }
  }).catch(() => ({ deny: 'The clodolt mod failed answering this call' }))

  // the code of a linked folder is CloDolt's: written there by export alone
  on('tool.call', { tool: 'Edit' }, ($, e, next) => {
    const deny = guarded(e.file_path)
    return deny ? { deny } : next(e)
  }).catch(($, e, next) => (next.called ? next(e) : { deny: 'The clodolt guard failed' }))
  on('tool.call', { tool: 'Write' }, ($, e, next) => {
    const deny = guarded(e.file_path)
    return deny ? { deny } : next(e)
  }).catch(($, e, next) => (next.called ? next(e) : { deny: 'The clodolt guard failed' }))

  on('tool.run', { tool: 'mcp__clodolt__test' }, async ($, e) => {
    const input = e as unknown as { change?: unknown; only?: unknown; platform?: unknown; command?: unknown; namespaces?: unknown; project?: unknown }
    const p = projectFor(input.project)
    if (typeof p !== 'string') return p
    const change =
      typeof input.change === 'string' && input.change
        ? input.change
        : ((await agentChange($, e.agentId))?.[1].id ?? (await current($))?.id)
    if (!change) return { deny: 'Name the change whose tests to run' }
    const names = (x: unknown) => (Array.isArray(x) ? x.filter(n => typeof n === 'string') : [])
    const nses = names(input.namespaces)
    if (input.command !== true && !nses.length) {
      const platform = PLATFORMS.find(x => x === input.platform)
      if (input.platform !== undefined && !platform) return { deny: `platform is one of ${PLATFORMS.join(', ')}` }
      const only = names(input.only)
      const asked =
        `{:change/id ${ednString(change)} :result/run? true` + (only.length ? ` :result/only [${only.map(ednString).join(' ')}]` : '') +
        (platform ? ` :result/platform :${platform}` : '') + '}'
      const answer = await send($, p, `{:test-results {${asked} ?r}}`, TEST_WAIT)
      void refresh($).catch(() => undefined)
      return cut(answer)
    }
    const q =
      `{:change/id ${ednString(change)} :test/run? true :test/wait-ms ${TEST_WAIT}` +
      (nses.length ? ` :test/namespaces [${nses.map(ednString).join(' ')}]` : '') +
      '}'
    // a run may outlast one request: ask again until it is done
    let r: Answer = { deny: 'No answer' }
    for (let i = 0; i < 6; i++) {
      r = await send($, p, `{:test-runs {${q} ?r}}`, TEST_WAIT + 60_000)
      if ('deny' in r || asMap(asMap(readEdn(r.result))['r'])[':test/state'] !== ':running') break
    }
    void refresh($).catch(() => undefined)
    return cut(r)
  }).catch(() => ({ deny: 'The clodolt mod failed answering this call' }))

  on('tool.run', { tool: 'mcp__clodolt__eval' }, async ($, e) => {
    const input = e as unknown as { code?: unknown; pattern?: unknown; ns?: unknown; change?: unknown; platform?: unknown; fresh?: unknown; project?: unknown }
    const p = projectFor(input.project)
    if (typeof p !== 'string') return p
    const text = (x: unknown) => (typeof x === 'string' && x.trim() ? x : undefined)
    const [code, pattern, ns] = [text(input.code), text(input.pattern), text(input.ns)]
    const platform = PLATFORMS.find((x) => x === input.platform)
    if (input.platform !== undefined && !platform) return { deny: `platform is one of ${PLATFORMS.join(', ')}` }
    if (code && !ns) return { deny: 'Code is evaluated in a namespace: give ns' }
    if (pattern && !code) return { deny: 'A pattern takes of what code answers: give code' }
    const change = text(input.change) ?? (await agentChange($, e.agentId))?.[1].id ?? (await current($))?.id
    if (!change) return { deny: 'Name the change whose code to run' }
    const q =
      `{:change/id ${ednString(change)}` +
      (ns ? ` :eval/ns ${ednString(ns)}` : '') +
      (code ? ` :eval/code ${ednString(code)}` : '') +
      (pattern ? ` :eval/pattern ${ednString(pattern)}` : '') +
      (platform ? ` :eval/platform :${platform}` : '') +
      (input.fresh === true ? ' :eval/fresh? true' : '') +
      '}'
    return cut(await send($, p, `{:evals {${q} ?r}}`, EVAL_WAIT))
  }).catch(() => ({ deny: 'The clodolt mod failed answering this call' }))

  on('tool.run', { tool: 'mcp__clodolt__write' }, async ($, e) => {
    const input = e as unknown as { effects?: unknown; why?: unknown; write?: unknown; project?: unknown }
    const p = projectFor(input.project)
    if (typeof p !== 'string') return p
    const text = (x: unknown) => (typeof x === 'string' && x.trim() ? x.trim() : undefined)
    const [effects, why, single] = [text(input.effects), text(input.why), text(input.write)]
    if (effects && single) return { deny: 'Give effects or write, not both' }
    if (effects && !why) return { deny: "Say why: it is the step's line in the project's log" }
    if (effects && !(effects.startsWith('[') && effects.endsWith(']')))
      return { deny: 'Effects are an EDN vector of [collection query value]' }
    const write = effects
      ? `{:operations {[nil {:op/kind :transact :op/description ${ednString(why!)} :op/effects ${effects}}] ?operation}}`
      : single
    if (!write) return { deny: 'Effects, or a write, are needed' }
    // an isolated subagent writes in its own change, not in the session's
    const own = await agentChange($, e.agentId)
    const session = own && (await read($, sessionChange))
    if (own && session && write.includes(session.id.slice(0, 8)))
      return { deny: `Write in your own change, ${own[1].id}, not in the session's (${session.id})` }
    const r = cut(await send($, p, write))
    if (!('deny' in r)) void refresh($).catch(() => undefined)
    return r
  }).catch(() => ({ deny: 'The clodolt mod failed answering this call' }))

  on('prompt.compose', async ($, e, next) => {
    const composed = await next(e)
    const c = e.traits.includes('analysis') ? await read($, sessionChange) : await current($)
    return { sections: [...composed.sections, { id: 'clodolt:guide', text: guide(c), scope: 'session' as const }] }
  })

  // A subagent run with worktree isolation works in a change of its own,
  // in its parent's folder: no files are made.
  on('vcs.isolate', async ($, e, next): Promise<VcsIsolateResult> => {
    if (e.for !== 'agent') return next(e)
    const copy = await $.vcs.detect({ path: e.from })
    const isLinkedHere = found.kind === 'project' && found.isLinked && e.from === folder
    if ((copy?.vcs !== 'clodolt' && !isLinkedHere) || found.kind !== 'project') return next(e)
    const all = await read($, agentChanges)
    const had = all[e.name]
    if (had && had.project === found.name) return { path: e.from, vcs: 'clodolt', branch: short(had.id), revision: had.id }
    let parent: string | undefined
    if (e.base === 'fresh') {
      const b = await changeAt($, `{:branch/name ${ednString(baseBranch)}}`)
      if ('deny' in b) return { deny: b.deny }
      parent = asString(b.value[':change/id'])
    } else {
      parent = (await agentChange($, e.parentAgentId))?.[1].id ?? (await current($))?.id
    }
    if (!parent) return { deny: 'No CloDolt change to start the agent from' }
    const made = await makeChange($, parent, `Agent ${e.name}`)
    if ('deny' in made) return { deny: made.deny }
    const mine: AgentChange = { project: found.name, id: made.id, parent, isTold: false, ...(e.agentId ? { agentId: e.agentId } : {}) }
    await update($, agentChanges, xs => ({ ...xs, [e.name]: mine }))
    void refresh($).catch(() => undefined)
    return { path: e.from, vcs: 'clodolt', branch: short(made.id), revision: made.id }
  })

  // the agent is told which change is its own, before its first request
  on('turn.start', async ($, e, next) => {
    const own = await agentChange($, e.agentId)
    if (own && !own[1].isTold) {
      const [name, a] = own
      await $.session.append({
        agentId: e.agentId,
        message: {
          type: 'user',
          content: [
            {
              type: 'text',
              text:
                `You work in CloDolt change ${a.id} of project ${a.project}, made for you on ${a.parent}: ` +
                "read and write in it, not in the session's change the system prompt names. Describe it once it holds work.",
            },
          ],
        },
      })
      await update($, agentChanges, xs => ({ ...xs, [name]: { ...a, isTold: true } }))
    }
    return next(e)
  })

  on('vcs.status', { vcs: 'clodolt' }, async ($, e): Promise<VcsStatusResult> => {
    if (found.kind !== 'project') return { unknown: noProject() }
    if (e.name) {
      const a = (await read($, agentChanges))[e.name]
      return a ? statusOf($, a.id) : { changes: [], unpublished: 0 }
    }
    const c = await current($)
    return c ? statusOf($, c.id) : { unknown: 'No CloDolt change' }
  })

  on('vcs.release', { vcs: 'clodolt' }, async ($, e): Promise<VcsReleaseResult> => {
    const a = (await read($, agentChanges))[e.name]
    if (!a) return { isReleased: true }
    if (!e.isDiscard && (await holdsWork($, a.id)) !== false) return { kept: `change ${a.id} holds work` }
    const r = await send($, a.project, `{:changes {[{:change/id ${ednString(a.id)}} nil] ?changes}}`)
    if ('deny' in r && !/No change/.test(r.deny)) return { kept: r.deny }
    await update($, agentChanges, xs => Object.fromEntries(Object.entries(xs).filter(([n]) => n !== e.name)))
    void refresh($).catch(() => undefined)
    return { isReleased: true, note: `abandoned CloDolt change ${short(a.id)}: /clodolt undo brings it back` }
  })

  on('vcs.detect', async ($, e, next) => {
    const below = await next(e)
    const inside = folder !== '' && (e.path === folder || e.path.startsWith(`${folder}/`))
    // a folder linked to a change is CloDolt's, a Git clone or not
    const linked = found.kind === 'project' && found.isLinked
    if (!inside || vcsMode === 'never' || (vcsMode === 'outside-git' && below && !linked)) return below
    const c = await current($)
    if (!c) return below
    return {
      vcs: 'clodolt',
      root: folder,
      mainRoot: folder,
      revision: c.id,
      // the model is told the branch: the change it works in
      branch: short(c.id),
      defaultBranch: baseBranch,
      remote: `${server}/${c.project}`,
    }
  })

  on('vcs.diff', { vcs: 'clodolt' }, async ($, e): Promise<VcsDiffResult> => {
    const c = await current($)
    if (!c) return { unknown: 'No CloDolt change' }
    return fileDiffs($, c.id, e.base === 'default' ? 'base' : 'parent', e.paths, e.isStatOnly)
  })
}

/** Why an edit of file `path` is refused: it is code of the linked folder's project. */
function guarded(path: string): string | null {
  if (found.kind !== 'project' || !found.isLinked || !path.startsWith(`${folder}/`) || !GRAPH_FILE.test(path)) return null
  return `${path} is code of CloDolt project ${found.name}: change it with the clodolt write tool, then export writes it here.`
}

/** An answer cut to what the model reads at most. */
function cut(a: Answer): Answer {
  if ('deny' in a || a.result.length <= MAX_ANSWER) return a
  return {
    result: `${a.result.slice(0, MAX_ANSWER)}\n… ${a.result.length - MAX_ANSWER} more characters: bind fewer entities or attributes`,
  }
}

/** What the model needs to start; the schema answers the rest. */
function guide(c: SessionChange | null): string {
  const where =
    found.kind === 'project'
      ? `CloDolt project \`${found.name}\` (served at ${server})`
      : found.kind === 'choose'
        ? `a CloDolt project at ${server}; none is chosen: pass \`project\` (${found.names.join(', ')})`
        : `a CloDolt project at ${server}, which is not answering yet`
  const clone =
    found.kind === 'project' && found.isLinked
      ? `\n\nThis folder (${folder}) is linked to the project: its files are a view of a change, its Clojure code CloDolt's. Change the code with \`write\`, never by editing files (an edit of a .clj file here is refused). \`export\` writes your change into the folder's files (only what it made differ) when something needs them: a build, an editor, or git, if the folder is also a Git clone and the person asks to commit or push there. An edit of a file here that is no code, or a git pull, \`sync\` reads into the change.`
      : found.kind === 'choose' && found.canImport
        ? '\n\nThis folder is not in CloDolt yet: the person imports it with /clodolt init (an empty folder starts a new project).'
        : ''
  const change = c
    ? `Your change is \`${c.id}\`${c.description ? ` ("${c.description}")` : ''}, on ${baseBranch}: read and write in it, and describe it (\`{:changes {[{:change/id "${c.id}"} {:change/description "what and why"}] ?changes}}\`) once it holds work. The person switches it with /clodolt.`
    : 'Work in a change of your own: `{:changes {[nil {:change/parents [base-change-id] :change/description "what and why"}] ?changes}}` makes one and answers it.'
  return `# CloDolt

This session works on the code of ${where}: a Clojure code graph in a database, where every reference is an edge to what it names and work is done in changes (as in jj), each write an operation that can be undone. Read and change the code with the clodolt tools \`pull\` and \`write\`, never by editing files: files are only exported from the graph.

${change}${clone}

The API is one data tree, read with lasagna patterns, EDN, written inside the project. \`?x\` binds what is there; a map whose key is a query looks an entity up in a collection. The answer is the bindings, EDN.

- History: \`{:changes {{:branch/name "main"} ?c}}\` is the change main is at; \`{:changes ?cs}\` the log; \`{:branches ?bs}\`; \`{:operations ?ops}\`, newest first.
- Code, per change (\`:change/id\`, or a unique prefix of it): \`{:namespaces {{:change/id c} ?nss}}\`; \`{:vars {{:change/id c :var/ns "a.util" :var/name "helper"} ?v}}\` (its \`:var/definition\` is the definition's id); \`{:definitions {{:change/id c :definition/id d} {:definition/code ?code}}}\`; \`{:files/text {{:change/id c :file/path "src/a/util.clj"} ?text}}\`; \`{:references {{:change/id c :var/id v} ?refs}}\`, where a var is used; \`{:diffs {{:change/id c} ?diff}}\`, what a change did to entities; \`{:files/diffs {{:change/id c} ?fs}}\`, the files whose text it changed, before and after.
- Code is Clojure text: \`:definition/code\` is a definition with the comments before it and the forms after it, as its namespace writes it, and is written back the same way. Symbols mean what Clojure resolves them to in the namespace (aliases, refers, clojure.core, its own vars); a symbol bound by a let or a parameter is a local. \`#clj/sym x\` keeps a symbol that would otherwise name a var.
- Writes are \`{collection {[query value] ?x}}\`, the key a vector: query nil creates, value nil deletes. \`?x\` is the entity as it now is, all of it; \`{:definition/id ?id}\` in its place answers just that. Without the vector it is a read. \`{:definitions {[nil {:change/id c :definition/file "src/a/util.clj" :definition/code "(defn twice [x] (* 2 x))"}] ?definitions}}\`; \`{:definitions {[{:change/id c :definition/id d} {:definition/code "…"}] ?definitions}}\`; a rename is \`{:vars {[{:change/id c :var/id v} {:var/name "new-name"}] ?vars}}\`, which every use follows; a definition is moved to another namespace by its file, \`{:definitions {[{:change/id c :definition/id d} {:definition/file "src/a/text.clj"}] ?definitions}}\`, uses and requires following (refused, saying why, when it cannot be: do not copy and delete instead); \`{:namespaces {[nil {:change/id c :ns/name "a.b" :ns/file "src/a/b.clj"}] ?namespaces}}\`.
- **A step of work is one operation.** Give \`write\` all it takes as \`effects\`, an EDN vector of \`[collection query value]\`, and \`why\`, its line in the log: \`[[:definitions {:change/id c :definition/id d} {:definition/code "…"}] [:definitions nil {:change/id c :definition/file "src/a/util.clj" :definition/code "…"}] [:changes {:change/id c} {:change/description "…"}]]\`. They are done in order, each seeing those before it, all or none: a function, its callers and its tests go together. A keyword as the id of what is created (\`:definition/id :f\`) names it to the effects after it; \`:op/tempids\` answers what it became. Do not write definitions one by one: every operation is a line someone reads, a step of undo, and space on disk. Write singly what is a step by itself.
- \`{:operations {[nil {:op/kind :undo}] ?operations}}\` undoes the project's last. A change on a protected branch (main) is immutable.
- CloDolt is the version control: a change is the unit of work, described as a commit message is. Work is delivered by moving main to it, \`{:branches {[{:branch/name "main"} {:branch/change c}] ?branches}}\` (main moves only forward, to a change after it), once the person agrees; a new change on top (\`{:changes {[nil {:change/parents [c]}] ?changes}}\`) starts the next piece of work.
- \`{:affected {{:change/id c} ?a}}\` is what a change changed and what depends on it, with the test namespaces among them. After a merge, or a rebase (as when a change under yours was rewritten), \`{:stale-uses {{:change/id c} ?s}}\` are the uses written for what the used was before it changed elsewhere: no conflict, but check each, most of all where \`:arguments\` changed.
- \`{:decisions {{:change/id c} ?ds}}\` is why the project is as it is: read it before you change its shape. A decision is \`{:decision/name :decision/why :decision/about [{:var/id v} {:ns/id n}] :decision/where rule :decision/enforced? boolean}\`, written like code; record one the person makes, in the change that carries it out. \`:decision/where\` is Datalog, as text, for what must not be, finding \`?unit\`, \`?var\` or \`?ns\`: \`"[(uses-ns ?unit ?ns) (under ?unit \\"src/web/\\") (under ?ns \\"src/db/\\")]"\`. \`{:violations {{:change/id c} ?vs}}\` is what your change adds that a decision is against: look before you call it done; main does not move to one that is enforced. \`:affected/decisions\` are those about what you changed: see if they still hold, and never change one without the person.
- \`eval\` evaluates code in a namespace of your change, as the graph has it now: try a function once it is written, look at real values, and without \`code\` check that the change loads. It defines nothing: what is to exist is written to the graph.
- \`test\` runs the tests your edits may have changed the result of, and answers for all: cheap, so run it after each step. A function's simplest tests are examples in its metadata, \`(defn half {:examples {[4] 2, [3] ratio?, ["x"] #(instance? ClassCastException %)}} [n] (/ n 2))\`: arguments to what is returned, a value, a pattern of one (maps match the keys they have), a predicate, which is also given what was thrown. Use \`deftest\` for several steps. With \`command\` it runs the project's own test command, for tests that touch files, databases or processes: once, before you call the work done. \`{:untested {{:change/id c} ?u}}\` is what your change adds that no pure test reaches: give each an example or a test, but those \`:untested/impure?\`, which are to hold no logic: move it out of them.
- A refused write says what to fix; the parts of a request that failed are under \`:errors\`, beside what did not. \`schema\` answers every collection, attribute and write.`
}
