import { expect, test } from 'claude-code/testing'
import type { TestBody } from 'claude-code/testing'

/** A server holding project `t`: the schema, and an answer to each pattern. */
const SCHEMA = '{:schema [:map {:closed true, :version "6"} [:projects [:map {:closed true} [:t [:map {:closed true} [:project {} :any]]]]]]}'

const OLD = '(ns a.u)\n\n(defn f [] 1)\n\n(defn g [] 2)\n'
const NEW = '(ns a.u)\n\n(defn f [] 1)\n\n(defn g [] 3)\n'

type On = Parameters<TestBody>[1]

/** Stands for the engine and `clodolt serve`; `sent` gathers the patterns
 * sent, `work` says whether the session's change holds any. */
function serve(
  on: On,
  sent: string[],
  {
    refuse = '',
    work = (): boolean => true,
    runs = [] as string[],
    files = [] as string[],
    ran = [] as string[],
    git = false,
  } = {},
) {
  // a project the registry is asked to make is there from then on
  const made: string[] = []
  const projects = () => ['t', ...made].map(n => `[:${n} [:map {:closed true} [:project {} :any]]]`).join(' ')
  on('fs.exists', (_, e) => ({ value: files.includes(e.path) }))
  on('process.run', (_, e) => {
    const script = e.argv.join(' ')
    ran.push(script)
    return { value: { exitCode: 0, stdout: script.includes("'checkout'") ? 'written src/a/u.clj' : 'ok', stderr: '', isStdoutTruncated: false, isStderrTruncated: false } }
  })
  on('tool.register', (_, e) => ({ value: { tool: `mcp__clodolt__${e.name}` } }))
  on('command.register', (_, e) => ({ value: { command: e.name } }))
  on('ui.status', () => ({ value: undefined }))
  on('session.start', (_, e) => ({ cwd: e.cwd }))
  on('session.end', (_, e) => ({ sessionId: e.sessionId }))
  on('vcs.detect', () =>
    git
      ? ({ vcs: 'git', root: '/w', mainRoot: '/w', revision: 'f00d', branch: 'main', defaultBranch: 'main', remote: null } as never)
      : null,
  )
  on('env.get', (_, e) => ({ value: e.name === 'HOME' ? '/home/me' : undefined }))
  on('turn.start', (_, e) => ({ turnId: e.turnId }))
  on('http.fetch', (_, e) => {
    if (e.url.endsWith('/api/_schema'))
      return { value: { status: 200, ok: true, headers: {}, text: SCHEMA.replace(/\[:t \[:map \{:closed true\} \[:project \{\} :any\]\]\]/, projects()) } }
    const body = String(e.init?.body)
    if (body === '{:pattern {:registry ?rs}}') {
      const dirs = made.map(n => ` {:project/name "${n}", :project/directory "/${n}", :project/deleted? false}`).join('')
      return { value: { status: 200, ok: true, headers: {}, text: `{rs [{:project/name "t", :project/directory "/w", :project/deleted? false}${dirs}]}` } }
    }
    const making = /^\{:pattern \{:registry \{\[nil \{:project\/name "([a-z0-9_-]+)"\}\] \?registry\}\}\}$/.exec(body)
    if (making) {
      sent.push(body)
      made.push(making[1]!)
      return { value: { status: 200, ok: true, headers: {}, text: '{}' } }
    }
    sent.push(body)
    const ok = (text: string) => ({ value: { status: 200, ok: true, headers: {}, text } })
    if (refuse && body.includes(':definitions')) return { value: { status: 422, ok: false, headers: {}, text: refuse } }
    if (body.includes(':evals')) return ok('{r {:eval/value "4"}}')
    if (body.includes(':result/run? true')) return ok('{r {:result/passed? true}}')
    if (body.includes(':test-runs')) return ok(runs.shift() ?? '{r nil}')
    if (body.includes('{:branch/name "main"}')) return ok('{c {:change/id "main0000main0000", :change/immutable? true}}')
    if (body.includes(':changes {[nil'))
      return body.includes('"Agent ')
        ? ok('{changes {:change/id "agen2222agen2222", :change/description "Agent w1"}}')
        : ok('{changes {:change/id "sess1111sess1111", :change/description "Claude Code session"}}')
    if (body.includes(':files/diffs'))
      return ok(`{fs [{:file/path "src/a/u.clj", :diff/status :changed, :text/old ${JSON.stringify(OLD)}, :text/new ${JSON.stringify(NEW)}}]}`)
    if (body.includes(':diffs')) return ok(work() ? '{es [{:diff/collection :definitions}]}' : '{es []}')
    return ok('{c {:change/id "abc"}}')
  })
}

const RUN = { origin: { kind: 'composer' }, presentation: { isFullscreen: false, columns: 100 } } as const

const start = ($: Parameters<TestBody>[0]) => $.session.start({ cwd: '/w', surface: 'terminal', isInteractive: true })

test('a session works in a change of its own on main, which the system prompt names', async ($, on) => {
  const sent: string[] = []
  serve(on, sent)
  on('prompt.compose', () => ({ sections: [] }))
  await start($)

  expect(sent[1]).toBe(
    '{:pattern {:projects {:t {:changes {[nil {:change/parents ["main0000main0000"] :change/description "Claude Code session"}] ?changes}}}}}',
  )
  const { sections } = await $.prompt.compose({
    model: 'm', promptModel: 'm', surfaces: ['terminal'], tools: [], outputStyle: null, traits: [],
  })
  const guide = sections.find(s => s.id === 'clodolt:guide')
  expect(guide?.scope).toBe('session')
  expect(guide?.text).toContain('CloDolt project `t`')
  expect(guide?.text).toContain('Your change is `sess1111sess1111`')
  expect(sent.filter(b => b.includes(':changes {[nil'))).toHaveLength(1)
})

test('a pull is a pattern inside the project, answered as the server answers', async ($, on) => {
  const sent: string[] = []
  serve(on, sent)
  await start($)

  const r = await $.tool.call({ tool: 'mcp__clodolt__pull', pattern: '{:vars ?vs}' })

  expect(sent.at(-1)).toBe('{:pattern {:projects {:t {:vars ?vs}}}}')
  expect(r.result).toBe('{c {:change/id "abc"}}')
})

test('a refused write says why', async ($, on) => {
  serve(on, [], { refuse: '{:errors [{:code :invalid-mutation, :reason "No var a.util/nope"}]}' })
  await start($)

  const r = await $.tool.call({ tool: 'mcp__clodolt__write', write: '{:definitions {[nil {}] ?definitions}}' })

  expect(r.isError).toBe(true)
  expect(r.text).toContain('No var a.util/nope')
})

test('a step of work is one operation, which says why', async ($, on) => {
  const sent: string[] = []
  serve(on, sent)
  await start($)
  const effects = '[[:vars {:change/id "x" :var/id 1} {:var/name "b"}] [:definitions nil {:change/id "x"}]]'

  await $.tool.call({ tool: 'mcp__clodolt__write', effects, why: 'Say "b"' })

  expect(sent.filter(b => b.includes(':op/kind'))).toEqual([
    `{:pattern {:projects {:t {:operations {[nil {:op/kind :transact :op/description "Say \\"b\\"" :op/effects ${effects}}] ?operation}}}}}`,
  ])
  const untold = await $.tool.call({ tool: 'mcp__clodolt__write', effects })
  expect(untold.isError).toBe(true)
  expect(untold.text).toContain('Say why')
})

test("/diff shows the change's files, from its parent", async ($, on) => {
  serve(on, [])
  await start($)

  const copy = await $.vcs.detect({ path: '/w/src' })
  expect(copy?.vcs).toBe('clodolt')
  expect(copy?.revision).toBe('sess1111sess1111')

  const d = await $.vcs.diff({ path: '/w', vcs: 'clodolt', base: 'head' })
  expect(d.base).toContain('its parent')
  expect(d.files?.[0]).toEqual({
    path: 'src/a/u.clj',
    renamedFrom: null,
    added: 1,
    removed: 1,
    isBinary: false,
    isUntracked: false,
    patch: '@@ -2,4 +2,4 @@\n \n (defn f [] 1)\n \n-(defn g [] 2)\n+(defn g [] 3)',
  })
})

test('/clodolt says what the change holds, and describes it', async ($, on) => {
  const sent: string[] = []
  serve(on, sent)
  await start($)

  const s = await $.command.run({ command: 'clodolt', args: '', ...RUN })
  expect(s.text).toContain('change sess1111sess1111')
  expect(s.text).toContain('src/a/u.clj +1 -1')

  await $.command.run({ command: 'clodolt', args: 'describe Bump g', ...RUN })
  expect(sent.at(-1)).toBe(
    '{:pattern {:projects {:t {:changes {[{:change/id "sess1111sess1111"} {:change/description "Bump g"}] ?changes}}}}}',
  )
})

test('a change the session made and left empty is abandoned at its end', async ($, on) => {
  const sent: string[] = []
  serve(on, sent, { work: () => false })
  await start($)
  await $.session.end({ reason: 'other', sessionId: 's', resume: { id: 's' } })

  expect(sent.at(-1)).toBe('{:pattern {:projects {:t {:changes {[{:change/id "sess1111sess1111"} nil] ?changes}}}}}')
})

test('a server that does not answer is said so', async ($, on) => {
  on('tool.register', (_, e) => ({ value: { tool: `mcp__clodolt__${e.name}` } }))
  on('command.register', (_, e) => ({ value: { command: e.name } }))
  on('ui.status', () => ({ value: undefined }))
  on('session.start', (_, e) => ({ cwd: e.cwd }))
  await start($)

  const r = await $.tool.call({ tool: 'mcp__clodolt__pull', pattern: '{:changes ?cs}' })

  expect(r.isError).toBe(true)
  expect(r.text).toContain('clodolt serve is not answering')
})

test('a subagent isolated by the mod works in a change of its own, on the session\'s, and is told so', async ($, on) => {
  const sent: string[] = []
  const told: string[] = []
  serve(on, sent)
  on('session.append', (_, e, next) => {
    told.push(`${e.agentId}: ${JSON.stringify(e.message.content)}`)
    return next(e)
  })
  await start($)

  const copy = await $.vcs.isolate({ name: 'w1', from: '/w', for: 'agent', agentId: 'a1', base: 'head' })
  expect(copy).toEqual({ path: '/w', vcs: 'clodolt', branch: 'agen2222agen', revision: 'agen2222agen2222' })
  expect(sent.at(-1)).toBe(
    '{:pattern {:projects {:t {:changes {[nil {:change/parents ["sess1111sess1111"] :change/description "Agent w1"}] ?changes}}}}}',
  )
  // the same name is the same copy
  expect(await $.vcs.isolate({ name: 'w1', from: '/w', for: 'agent', agentId: 'a1', base: 'head' })).toEqual(copy)

  await $.turn.start({ text: 'go', turnId: 't1', agentId: 'a1' })
  await $.turn.start({ text: '', turnId: 't2', agentId: 'a1' })
  expect(told).toHaveLength(1)
  expect(told[0]).toContain('a1: ')
  expect(told[0]).toContain('agen2222agen2222')

  const r = await $.tool.call({
    tool: 'mcp__clodolt__write',
    write: '{:definitions {[{:change/id "sess1111" :definition/id "d"} nil] ?definitions}}',
    agentId: 'a1',
  } as never)
  expect(r.isError).toBe(true)
  expect(r.text).toContain('Write in your own change, agen2222agen2222')
})

test("an agent's change with work is kept; an empty one is abandoned", async ($, on) => {
  const sent: string[] = []
  let work = true
  serve(on, sent, { work: () => work })
  await start($)
  await $.vcs.isolate({ name: 'w1', from: '/w', for: 'agent', agentId: 'a1', base: 'head' })

  const status = await $.vcs.status({ path: '/w', name: 'w1', vcs: 'clodolt', agentId: 'a1' })
  expect(status.changes).toEqual([{ path: 'src/a/u.clj', state: 'modified' }])

  const kept = await $.vcs.release({ path: '/w', name: 'w1', vcs: 'clodolt', agentId: 'a1', isDiscard: false, reason: 'the subagent ended' })
  expect(kept.kept).toContain('agen2222agen2222')

  work = false
  const gone = await $.vcs.release({ path: '/w', name: 'w1', vcs: 'clodolt', agentId: 'a1', isDiscard: false, reason: 'the subagent ended' })
  expect(gone.isReleased).toBe(true)
  expect(sent.at(-1)).toBe('{:pattern {:projects {:t {:changes {[{:change/id "agen2222agen2222"} nil] ?changes}}}}}')
})

test("test runs the session's change's tests, asking again while the run goes on", async ($, on) => {
  const sent: string[] = []
  const done = '{r {:test/state :done, :test/passed? false, :test/counts {:tests 2, :assertions 2, :failures 1, :errors 0}}}'
  serve(on, sent, { runs: ['{r {:test/state :running}}', done] })
  await start($)

  const r = await $.tool.call({ tool: 'mcp__clodolt__test', namespaces: ['a.u-test'] } as never)

  const asked = sent.filter(b => b.includes(':test/run? true'))
  expect(asked).toHaveLength(2)
  expect(asked[0]).toBe(
    '{:pattern {:projects {:t {:test-runs {{:change/id "sess1111sess1111" :test/run? true :test/wait-ms 480000 :test/namespaces ["a.u-test"]} ?r}}}}}',
  )
  expect(r.result).toBe(done)
})

test('test asks by default for results by test, running those not known', async ($, on) => {
  const sent: string[] = []
  serve(on, sent)
  await start($)

  const r = await $.tool.call({ tool: 'mcp__clodolt__test' } as never)
  const asked = () => sent.filter(b => b.includes(':result/run? true')).at(-1)
  expect(asked()).toBe('{:pattern {:projects {:t {:test-results {{:change/id "sess1111sess1111" :result/run? true} ?r}}}}}')
  expect(r.result).toBe('{r {:result/passed? true}}')

  await $.tool.call({ tool: 'mcp__clodolt__test', change: 'abc', only: ['a.u/f'] } as never)
  expect(asked()).toBe('{:pattern {:projects {:t {:test-results {{:change/id "abc" :result/run? true :result/only ["a.u/f"]} ?r}}}}}')

  await $.tool.call({ tool: 'mcp__clodolt__test', platform: 'cljs' } as never)
  expect(asked()).toBe('{:pattern {:projects {:t {:test-results {{:change/id "sess1111sess1111" :result/run? true :result/platform :cljs} ?r}}}}}')

  await $.tool.call({ tool: 'mcp__clodolt__test', command: true } as never)
  expect(sent.filter(b => b.includes(':test/run? true'))).toHaveLength(1)
})

test("eval runs code in the session's change", async ($, on) => {
  const sent: string[] = []
  serve(on, sent)
  await start($)

  const r = await $.tool.call({ tool: 'mcp__clodolt__eval', ns: 'a.u', code: '(f "x")' } as never)
  expect(sent.at(-1)).toBe(
    '{:pattern {:projects {:t {:evals {{:change/id "sess1111sess1111" :eval/ns "a.u" :eval/code "(f \\"x\\")"} ?r}}}}}',
  )
  expect(r.result).toBe('{r {:eval/value "4"}}')

  await $.tool.call({ tool: 'mcp__clodolt__eval', change: 'abc', fresh: true } as never)
  expect(sent.at(-1)).toBe('{:pattern {:projects {:t {:evals {{:change/id "abc" :eval/fresh? true} ?r}}}}}')

  await $.tool.call({ tool: 'mcp__clodolt__eval', change: 'abc', ns: 'a.u', code: '(g)', pattern: '{:a "x" :b ?b}' } as never)
  expect(sent.at(-1)).toBe('{:pattern {:projects {:t {:evals {{:change/id "abc" :eval/ns "a.u" :eval/code "(g)" :eval/pattern "{:a \\"x\\" :b ?b}"} ?r}}}}}')
  const alone = await $.tool.call({ tool: 'mcp__clodolt__eval', change: 'abc', pattern: '?x' } as never)
  expect(JSON.stringify(alone)).toContain('give code')

  await $.tool.call({ tool: 'mcp__clodolt__eval', change: 'abc', platform: 'bb' } as never)
  expect(sent.at(-1)).toBe('{:pattern {:projects {:t {:evals {{:change/id "abc" :eval/platform :bb} ?r}}}}}')

  const asked = sent.length
  const other = await $.tool.call({ tool: 'mcp__clodolt__eval', platform: 'cljr' } as never)
  expect(JSON.stringify(other)).toContain('platform is one of clj, bb, cljs')
  const no = await $.tool.call({ tool: 'mcp__clodolt__eval', code: '1' } as never)
  expect(no.isError).toBe(true)
  expect(no.text).toContain('give ns')
  expect(sent).toHaveLength(asked)
})

const LINKED = ['/w/deps.edn', '/w/.clodolt/working-copy.edn']

test('in a linked clone, editing code is refused, and export writes the change through the clodolt command', async ($, on) => {
  const ran: string[] = []
  serve(on, [], { files: LINKED, ran })
  on('tool.call', () => ({ result: { text: 'edited' } }) as never)
  await start($)

  const edit = await $.tool.call({ tool: 'Edit', file_path: '/w/src/a/u.clj', old_string: 'a', new_string: 'b' } as never)
  expect((edit as { deny?: string }).deny).toContain('is code of CloDolt project t')
  const readme = await $.tool.call({ tool: 'Edit', file_path: '/w/README.md', old_string: 'a', new_string: 'b' } as never)
  expect((readme as { deny?: string }).deny).toBeUndefined()

  const r = await $.tool.call({ tool: 'mcp__clodolt__export' } as never)
  expect(r.result).toBe('written src/a/u.clj')
  expect(ran.at(-1)).toContain("'clodolt' 'checkout' 'sess1111sess1111' '/w'")
  expect(ran.at(-1)).toContain('devenv shell --')
  expect(ran.at(-1)).toContain("CLODOLT_DATA='/home/me/.clodolt/data'")
})

test('a linked folder is under CloDolt even when it is a Git clone', async ($, on) => {
  serve(on, [], { files: LINKED, git: true })
  await start($)
  expect((await $.vcs.detect({ path: '/w/src' }))?.vcs).toBe('clodolt')
})

test('a Git clone not linked keeps git', async ($, on) => {
  serve(on, [], { files: ['/w/deps.edn'], git: true })
  await start($)
  expect((await $.vcs.detect({ path: '/w/src' }))?.vcs).toBe('git')
})

test('/clodolt init in an empty folder, no git in it, starts a new project and links the folder', async ($, on) => {
  const sent: string[] = []
  const ran: string[] = []
  serve(on, sent, { ran })
  on('prompt.compose', () => ({ sections: [] }))
  await $.session.start({ cwd: '/n', surface: 'terminal', isInteractive: true })
  const { sections } = await $.prompt.compose({
    model: 'm', promptModel: 'm', surfaces: ['terminal'], tools: [], outputStyle: null, traits: [],
  })
  expect(sections.find(s => s.id === 'clodolt:guide')?.text).toContain('an empty folder starts a new project')

  const r = await $.command.run({ command: 'clodolt', args: 'init', ...RUN })
  expect(sent).toContain('{:pattern {:registry {[nil {:project/name "n"}] ?registry}}}')
  expect(ran.some(c => c.includes("'clodolt' 'import' '/n'"))).toBe(true)
  expect(ran.at(-1)).toContain("'clodolt' 'link' '/n' 'sess1111sess1111'")
  expect((r as { text?: string }).text).not.toContain('not one to import')
})

test('/clodolt init refuses the home folder', async ($, on) => {
  const sent: string[] = []
  serve(on, sent)
  await $.session.start({ cwd: '/home/me', surface: 'terminal', isInteractive: true })
  const r = await $.command.run({ command: 'clodolt', args: 'init', ...RUN })
  expect((r as { text?: string }).text).toContain('not one to import')
  expect(sent.some(b => b.includes(':registry {[nil'))).toBe(false)
})
