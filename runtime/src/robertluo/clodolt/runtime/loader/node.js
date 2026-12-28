// The process that runs a change's ClojureScript, compiled by loader/cljs.clj: loads
// namespaces, evaluates code, and writes what that came to, EDN, to a file.
//   node --enable-source-maps node.js OUT REQUEST ANSWER
// REQUEST is JavaScript: {nses, ours, js}.
const fs = require('fs'), path = require('path')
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
      cljs.core._STAR_print_length_STAR_ = 200
      cljs.core._STAR_print_level_STAR_ = 20
      r.value = cljs.core.pr_str(v)
    } catch (e) { r.thrown = told(e) }
  }
  r.out = printed
  r.loaded = q.ours.filter((n) => { try { return !!goog.getObjectByName(cljs.core.munge(n)) } catch (e) { return false } })
  fs.writeFileSync(answer, edn(r))
  process.exit(0)
}
main()
