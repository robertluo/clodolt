// The process that runs a change's ClojureScript, compiled by loader/cljs.clj: loads
// namespaces, evaluates code, and writes what that came to, EDN, to a file.
//   node --enable-source-maps node.js OUT REQUEST ANSWER
// REQUEST is JavaScript: {nses, ours, js, pull, most}, or with {tests, limit} what it is to run.
const fs = require('fs'), path = require('path'), { Worker } = require('worker_threads')
const [out, request, answer] = process.argv.slice(2)

const edn = (x) =>
  x === null || x === undefined ? 'nil'
  : Array.isArray(x) ? '[' + x.map(edn).join(' ') + ']'
  : typeof x === 'object' ? '{' + Object.entries(x).filter(([, v]) => v !== undefined).map(([k, v]) => ':' + k + ' ' + edn(v)).join(' ') + '}'
  : JSON.stringify(x)

// [file line top?] of each line of a stack, `top?` of what is in no function
const frames = (stack) =>
  String(stack || '').split('\n').flatMap((l) => {
    const m = /^\s+at (?:(.*) \()?(?:file:\/\/)?(\/.*?):(\d+):\d+\)?$/.exec(l)
    return m ? [[m[2], Number(m[3]), m[1] === undefined || m[1] === 'Object.<anonymous>']] : []
  })

const told = (thrown) => {
  let e = thrown
  while (e instanceof Error && e.cause) e = e.cause
  const c = global.cljs && cljs.core
  const data = c && c.ex_data(e)
  return {
    message: e instanceof Error ? e.message : c ? c.pr_str(e) : String(e),
    type: c && c.ExceptionInfo && e instanceof c.ExceptionInfo ? 'cljs.core/ExceptionInfo' : (e && e.constructor && e.constructor.name) || 'nil',
    data: data ? c.pr_str(data) : undefined,
    frames: frames(e && e.stack),
  }
}

// Whole or not at all: a test may end the process at any time.
const answered = (text) => { fs.writeFileSync(answer + '.part', text); fs.renameSync(answer + '.part', answer) }

// Node cannot stop a loop, so another thread looks at the time: it answers for a test
// that is late, and those before it, and ends the process.
const watcher = (limit) => new Worker(`
  const { parentPort, workerData: { answer, limit } } = require('worker_threads'), fs = require('fs')
  const results = []
  let timer
  const late = () => {
    fs.writeFileSync(answer + '.late', '{:results [' + [...results, '{:passed? false :late ' + limit + '}'].join(' ') + ']}')
    fs.renameSync(answer + '.late', answer)
    process.kill(process.pid, 'SIGKILL')
  }
  parentPort.on('message', (r) => {
    clearTimeout(timer)
    if (r === null) timer = setTimeout(late, limit)
    else results.push(r)
  })`, { eval: true, workerData: { answer, limit } })

// The first of namespaces `needs`, in the order they are loaded in, that does not load.
const tried = new Map()
const broken = (needs) => {
  for (const n of needs) {
    if (!tried.has(n)) {
      try { goog.require(n); tried.set(n, null) } catch (e) { tried.set(n, { ns: cljs.core.demunge(n), ...told(e) }) }
    }
    if (tried.get(n)) return tried.get(n)
  }
}

// Runs the tests one after another. One that ends the process is told as that.
const runTests = async ({ tests, ours, limit }, takeOut) => {
  goog.require('clodolt_loader.node_tests')
  const watch = watcher(limit), results = []
  const all = () => '{:results [' + results.join(' ') + ']}'
  let running = false, why = { message: 'The process ended without an answer.', type: 'ended', frames: [] }
  process.on('uncaughtException', (e) => { why = told(e); process.exit(1) })
  process.on('exit', () => {
    if (running) { results.push(edn({ 'passed?': false, ended: why })); answered(all()) }
  })
  const run = async (t) => {
    const failed = broken(t.needs)
    if (failed) return edn({ 'passed?': false, failed })
    let it
    try { it = (0, eval)('(' + t.js + ')') } catch (e) { return edn({ 'passed?': false, failed: { ns: cljs.core.demunge(t.needs[t.needs.length - 1]), ...told(e) } }) }
    return clodolt_loader.node_tests.run(cljs.core.vec(ours), it, !!t.examples, told, frames, takeOut)
  }
  for (const t of tests) {
    takeOut()
    watch.postMessage(null)
    running = true
    const r = t.result || await run(t)
    running = false
    results.push(r)
    watch.postMessage(r)
  }
  answered(all())
  process.exit(0)
}

const main = async () => {
  Error.stackTraceLimit = 100
  const q = (0, eval)('(' + fs.readFileSync(request, 'utf8') + ')')
  require(path.join(out, 'goog/bootstrap/nodejs.js'))
  require(path.join(out, 'clodolt_deps.js'))
  goog.require('cljs.core')
  let printed = ''
  const print = (s) => { printed += s }
  cljs.core.set_print_fn_BANG_(print)
  cljs.core.set_print_err_fn_BANG_(print)
  cljs.core._STAR_print_newline_STAR_ = true
  for (const k of ['log', 'info', 'warn', 'error', 'debug']) console[k] = (...xs) => print(xs.map(String).join(' ') + '\n')
  if (q.tests) return runTests(q, () => { const s = printed; printed = ''; return s })
  const r = {}
  const failed = []
  for (const n of q.nses) {
    try { goog.require(n) } catch (e) { failed.push({ ns: cljs.core.demunge(n), ...told(e) }) }
  }
  if (failed.length) r.failed = failed
  else if (q.js.length) {
    try {
      let v
      // one that is a promise is waited for
      for (const j of q.js) v = await (0, eval)(j)
      goog.require('clodolt_loader.tell')
      if (q.pull) {
        goog.require('clodolt_loader.pull')
        Object.assign(r, cljs.core.clj__GT_js((0, eval)('(' + q.pull + ')')((pattern, functions, x) => clodolt_loader.pull.pulled(pattern, functions, q.most, x), v)))
      } else Object.assign(r, cljs.core.clj__GT_js(clodolt_loader.tell.answered(v, q.most)))
    } catch (e) { r.thrown = told(e) }
  }
  r.out = printed
  r.loaded = q.ours.filter((n) => { try { return !!goog.getObjectByName(cljs.core.munge(n)) } catch (e) { return false } })
  fs.writeFileSync(answer, edn(r))
  process.exit(0)
}
main()
