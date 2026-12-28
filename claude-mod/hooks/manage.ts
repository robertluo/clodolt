// Running CloDolt for the mod: `clodolt serve`, shared by every session and
// started detached on first need (data under ~/.clodolt), and the clodolt
// command for what the server does not do: importing a folder, and the
// files of a linked clone (`link`, `checkout`, `sync`). The command opens
// the same databases beside the server. Everything runs through devenv in
// the CloDolt checkout (`home`), which holds the Clojure CLI.
import type { $ } from './client'

/** The CloDolt checkout; the folder above the mod's by default. */
let home = ''
let isManaged = true
let serverUrl = 'http://127.0.0.1:8180'

export function configureManage(options: { [k: string]: unknown }, server: string) {
  home = String(options.home || '')
  isManaged = options.manage !== false && options.manage !== 'off'
  serverUrl = server
}

/** Single quotes for sh. */
const q = (s: string) => `'${s.replace(/'/g, `'\\''`)}'`

async function homeOf($: $): Promise<string> {
  return home || $.plugin.root.replace(/\/[^/]+\/?$/, '')
}

async function dataDir($: $): Promise<string> {
  return `${(await $.env.get('HOME')) ?? '/tmp'}/.clodolt`
}

/** The server's port, when it is this machine's: the one the mod may start. */
function localPort(): number | null {
  const m = /^https?:\/\/(127\.0\.0\.1|localhost)(?::(\d+))?(\/|$)/.exec(serverUrl)
  return m ? Number(m[2] ?? 80) : null
}

/** The command line that runs `argv` in CloDolt's environment, on the mod's
 * databases: devenv's own database name unset, so nothing is made of it. */
async function inDevenv($: $, argv: string[], env: { [k: string]: string } = {}): Promise<string> {
  const vars = Object.entries({ CLODOLT_DATA: `${await dataDir($)}/data`, ...env }).map(([k, v]) => `${k}=${q(v)}`)
  const unset = 'CLODOLT_DATABASE' in env ? [] : ['-u', 'CLODOLT_DATABASE']
  return ['devenv', 'shell', '--', 'env', ...unset, ...vars, ...argv.map(q)].join(' ')
}

async function sh($: $, script: string, timeoutMs = 120_000) {
  return $.process.run(['sh', '-c', script], { cwd: await homeOf($), timeoutMs })
}

/** Where clodolt's own output starts, past devenv's greeting. */
const MARK = '@@clodolt@@'

/** Runs the clodolt command in CloDolt's environment. `database` names the
 * project's database for the commands that work on one directly. */
export async function cli($: $, args: string[], database?: string, timeoutMs = 600_000) {
  // devenv greets on entering its shell: what clodolt says comes after the mark
  const marked = ['sh', '-c', `echo ${MARK}; exec "$@"`, 'sh', 'clodolt', ...args]
  const r = await sh($, `${await inDevenv($, marked, database ? { CLODOLT_DATABASE: database } : {})} 2>&1`, timeoutMs)
  const at = r.stdout.lastIndexOf(MARK)
  const said = at < 0 ? r.stdout : r.stdout.slice(at + MARK.length)
  const out = said.split('\n').filter(l => !/SLF4J/.test(l)).join('\n').trim()
  return { ok: r.exitCode === 0, text: out }
}

/** Whether something listens on `port` here. */
async function listening($: $, port: number): Promise<boolean> {
  const r = await $.process.run(['sh', '-c', `nc -z 127.0.0.1 ${port}`], { timeoutMs: 5_000 })
  return r.exitCode === 0
}

/** Starts the mod's server when it is not running, detached, and waits for it
 * to answer. */
export async function startServers($: $): Promise<{ ok: true } | { why: string }> {
  const port = localPort()
  if (!isManaged) return { why: 'the mod does not start servers (its option `manage` is off)' }
  if (port === null) return { why: `${serverUrl} is not this machine's: the mod starts only a local server` }
  const data = await dataDir($)
  if (!(await listening($, port))) {
    const serve = await inDevenv($, ['clodolt', 'serve', '--port', String(port)])
    await sh($, `mkdir -p ${q(data)} && (nohup ${serve} >> ${q(`${data}/server.log`)} 2>&1 &)`)
  }
  const up = await sh(
    $,
    `for i in $(seq 240); do curl -sf -o /dev/null ${q(`${serverUrl}/api/_schema`)} && exit 0; sleep 1; done; exit 1`,
    300_000,
  )
  return up.exitCode === 0 ? { ok: true } : { why: `clodolt serve did not answer at ${serverUrl}: see ${data}/server.log` }
}

/** Stops the mod's server, whoever started it. */
export async function stopServers($: $): Promise<string> {
  const port = localPort()
  if (port === null) return `${serverUrl} is not this machine's: nothing to stop`
  await sh($, `lsof -ti tcp:${port} -sTCP:LISTEN | xargs kill 2>/dev/null; true`, 30_000)
  return `Stopped what listened on ${port}`
}

export function managesServers(): boolean {
  return isManaged && localPort() !== null
}
