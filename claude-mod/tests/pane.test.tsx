import { expect, test } from 'claude-code/testing'
import type { TestBody } from 'claude-code/testing'

const SCHEMA = '{:schema [:map {:closed true, :version "6"} [:projects [:map {:closed true} [:t [:map {:closed true} [:project {} :any]]]]]]}'
const OLD = '(ns a.u)\n\n(defn f [] 1)\n\n(defn g [] 2)\n'
const NEW = '(ns a.u)\n\n(defn f [] 1)\n\n(defn g [] 3)\n'
const MAIN = 'main0000main0000'
const SESSION = 'sess1111sess1111'
const AGENT = 'agen2222agen2222'
const MERGE = 'merg3333merg3333'

const PANE = {
  plugin: 'clodolt',
  component: 'Pane',
  requestId: 'clodolt',
  surface: 'terminal',
  props: {
    title: 'CloDolt',
    isFocused: false,
    bodyColumns: 80,
    placement: 'dock',
    scroll: { offset: 0, bodyRows: 40 },
    view: {},
  },
} as const

type On = Parameters<TestBody>[1]

const change = (id: string, description: string, parent: string) =>
  `{:change/id "${id}", :change/description "${description}", :change/parents ["${parent}"], :change/immutable? false, :change/conflicted? false}`

/** The engine and `clodolt serve`, for the pane: `sent` gathers what was
 * sent, `told` what the model was told. */
function serve(on: On, sent: string[], told: string[]) {
  on('fs.exists', () => ({ value: false }))
  on('tool.register', (_, e) => ({ value: { tool: `mcp__clodolt__${e.name}` } }))
  on('command.register', (_, e) => ({ value: { command: e.name } }))
  on('ui.status', () => ({ value: undefined }))
  on('ui.open', () => ({ value: { isPlaced: true } }))
  on('session.start', (_, e) => ({ cwd: e.cwd }))
  on('vcs.detect', (_, e) => ({ vcs: 'clodolt', root: e.path, mainRoot: e.path, revision: null, branch: null, defaultBranch: null, remote: null }) as never)
  on('session.append', (_, e, next) => {
    told.push(JSON.stringify(e.message.content))
    return next(e)
  })
  on('http.fetch', (_, e) => {
    if (e.url.endsWith('/api/_schema')) return { value: { status: 200, ok: true, headers: {}, text: SCHEMA } }
    const body = String(e.init?.body)
    if (body === '{:pattern {:registry ?rs}}')
      return { value: { status: 200, ok: true, headers: {}, text: '{rs [{:project/name "t", :project/directory "/w", :project/deleted? false}]}' } }
    sent.push(body)
    const ok = (text: string) => ({ value: { status: 200, ok: true, headers: {}, text } })
    if (body.includes('{:branch/name "main"}')) return ok(`{c {:change/id "${MAIN}", :change/immutable? true}}`)
    if (body.includes(':changes {[nil')) {
      if (body.includes(`[\"${SESSION}\" \"${AGENT}\"]`)) return ok(`{changes {:change/id "${MERGE}"}}`)
      return ok(`{changes {:change/id "${body.includes('"Agent ') ? AGENT : SESSION}", :change/description "x"}}`)
    }
    if (body.includes(':op/kind :undo')) return ok('{operations {:op/description "amend change sess1111"}}')
    if (body.includes(':operations ?ops'))
      return ok('{ops [{:op/id "o2", :op/kind :amend, :op/description "amend change sess1111", :op/change "sess1111", :op/time #inst "2026-12-10T10:05:00.000-00:00"} {:op/id "o1", :op/kind :amend, :op/description "an edit before", :op/change "sess1111", :op/time #inst "2026-12-10T10:04:00.000-00:00"} {:op/id "o0", :op/kind :transact, :op/description "a step that says why", :op/change "sess1111", :op/time #inst "2026-12-10T10:03:00.000-00:00"}]}')
    const id = /:change\/id "([a-z0-9]+)"/.exec(body)?.[1]
    if (body.includes(':test-results') && id === MERGE)
      return ok('{t {:result/passed? false, :result/counts {:passed 4, :failed 1, :kept 0, :unknown 2, :left 0}, :result/by-platform {:cljs {:passed 1, :failed 1, :kept 0, :unknown 2, :left 0}, :clj {:passed 3, :failed 0, :kept 0, :unknown 0, :left 0}}, :result/failed-tests [{:result/name "a.u-test/adds", :result/platform :cljs}]}}')
    if (body.includes(':test-results')) return ok(id === AGENT ? '{t nil}' : '{t {:result/passed? false, :result/counts {:passed 1, :failed 1, :kept 2, :unknown 3, :left 0}, :result/failed-tests [{:result/name "a.u-test/adds"}]}}')
    if (body.includes(':stale-uses'))
      return ok(id !== MERGE ? '{st []}' : '{st [{:stale/name "a.u/g", :stale/file "src/a/u.clj", :stale/side "x", :stale/uses [{:affected/name "a.u/f", :affected/how [:arguments]}]}]}')
    if (body.includes(':violations'))
      return ok(id !== MERGE ? '{vs []}' : '{vs [{:violation/name "layers", :violation/why "", :violation/enforced? true, :violation/found [{:violation/item "a.u/g", :violation/with ["b.x"]}]}]}')
    if (id === MERGE && body.includes(':files/diffs'))
      return ok(`{c {:change/id "${MERGE}", :change/description "x", :change/parents ["${SESSION}" "${AGENT}"], :change/immutable? false, :change/conflicted? false} fs []}`)
    if (body.includes(':files/diffs')) {
      const c = id === AGENT ? change(AGENT, 'Add thrice', MAIN) : change(id ?? SESSION, 'Claude Code session', MAIN)
      const fs = id === AGENT ? '[]' : `[{:file/path "src/a/u.clj", :diff/status :changed, :text/old ${JSON.stringify(OLD)}, :text/new ${JSON.stringify(NEW)}}]`
      return ok(`{c ${c} fs ${fs}}`)
    }
    return ok('{}')
  })
}

const start = ($: Parameters<TestBody>[0]) => $.session.start({ cwd: '/w', surface: 'terminal', isInteractive: true })

test("the pane shows the session's change, its files and a file's patch, on every surface", async ($, on) => {
  serve(on, [], [])
  await start($)
  for (const surface of ['terminal', 'desktop', 'vscode', 'mobile'] as const) {
  const ui = await $.ui.mount({ ...PANE, surface })
  await ui.press({ key: 'refresh' })

  expect((await ui.find({ key: `c:${SESSION}` }))?.text).toContain('session sess1111sess Claude Code session 1 file')
  expect((await ui.find({ type: 'Text', text: /amend change/ }))?.text).toContain('amend amend change sess1111')
  // edits that follow each other are one line; a step that says why is its own
  expect((await ui.find({ type: 'Text', text: /amend change/ }))?.text).toContain('(+1 edit before)')
  expect(await ui.find({ type: 'Text', text: /an edit before/ })).toBeUndefined()
  expect((await ui.find({ type: 'Text', text: /a step that says why/ }))?.text).not.toContain('(+')
  expect((await ui.find({ type: 'Text', text: /^tests/ }))?.text).toBe('tests 1 failed, 1 passed, 3 to run')
  expect(await ui.find({ type: 'Text', text: 'a.u-test/adds' })).toBeTruthy()

  await ui.press({ key: `f:${SESSION}:src/a/u.clj` })
  const patch = await ui.find({ type: 'Markdown' })
  expect(patch?.text).toContain('-(defn g [] 2)')
  expect(patch?.text).toContain('+(defn g [] 3)')
  await ui.press({ key: `f:${SESSION}:src/a/u.clj` })
  await ui.unmount()
  }
})

test("accepting an agent's change made on main merges it with the session's, which moves there", async ($, on) => {
  const sent: string[] = []
  const told: string[] = []
  serve(on, sent, told)
  await start($)
  await $.vcs.isolate({ name: 'w1', from: '/w', for: 'agent', agentId: 'a1', base: 'fresh' })
  const ui = await $.ui.mount(PANE)
  await ui.press({ key: 'refresh' })

  await ui.press({ key: `c:${AGENT}` })
  await ui.press({ key: `accept:${AGENT}` })

  expect(sent).toContain(
    `{:pattern {:projects {:t {:changes {[nil {:change/parents ["${SESSION}" "${AGENT}"] :change/description "x"}] ?changes}}}}}`,
  )
  expect(told.join('\n')).toContain(`The session's change is now ${MERGE}`)
  expect((await ui.find({ key: `c:${MERGE}` }))?.text).toContain('session merg3333merg')
  await ui.press({ key: `c:${MERGE}` })
  expect((await ui.find({ type: 'Text', text: /^check/ }))?.text).toBe('check a.u/g: it uses a.u/f, whose arguments changed elsewhere')
  expect((await ui.find({ type: 'Text', text: /^tests/ }))?.text).toBe('tests clj: 3 passed · cljs: 1 failed, 1 passed, 2 to run')
  expect(await ui.find({ type: 'Text', text: 'a.u-test/adds (cljs)' })).toBeTruthy()
  expect((await ui.find({ type: 'Text', text: /is against/ }))?.text).toBe('a.u/g is against "layers", by b.x')
  expect(await ui.find({ key: `c:${AGENT}` })).toBeUndefined()
  await ui.unmount()
})

test('test in the pane runs what is not known, once at a time', async ($, on) => {
  const sent: string[] = []
  serve(on, sent, [])
  await start($)
  const ui = await $.ui.mount({ ...PANE, surface: 'terminal' })
  await ui.press({ key: 'refresh' })
  await ui.press({ key: `test:${SESSION}` })
  const runs = sent.filter(b => b.includes(':result/run? true'))
  expect(runs).toEqual([`{:pattern {:projects {:t {:test-results {{:change/id "${SESSION}" :result/run? true} ?t}}}}}`])
  await ui.unmount()
})

test('undo in the pane undoes the last operation and tells the model', async ($, on) => {
  const sent: string[] = []
  const told: string[] = []
  serve(on, sent, told)
  await start($)
  const ui = await $.ui.mount(PANE)
  await ui.press({ key: 'refresh' })

  await ui.press({ key: 'undo' })

  expect(sent).toContain('{:pattern {:projects {:t {:operations {[nil {:op/kind :undo}] ?operations}}}}}')
  expect(told.join('\n')).toContain('undid the last operation')
  expect((await ui.find({ type: 'Text', text: /Undone/ }))?.text).toBe('Undone: amend change sess1111')
  await ui.unmount()
})
