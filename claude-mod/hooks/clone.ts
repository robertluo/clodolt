// The session's folder as CloDolt's: imported as a project (an empty one
// starts a new project) and linked to it (`/clodolt init`), so that the
// folder is a view of a change. CloDolt is its version control: work is
// done in changes and delivered by moving main. `export` writes the
// session's change into the folder (only what the change made differ), for
// what reads files: a build, an editor, or git where the folder is also a
// Git clone; `sync` reads what was done there (an edit, a git pull) into
// the change.
import { current, folder, found, isImportable, refind, server } from './client'
import type { $ } from './client'
import { ednString } from './edn'
import { cli, startServers } from './manage'

type Said = { ok: boolean; text: string; context?: string[] }

/** A project name from a folder's: what the registry takes. */
export function projectName(dir: string): string {
  const base = dir.replace(/\/+$/, '').replace(/.*\//, '')
  const name = base.toLowerCase().replace(/[^a-z0-9_-]+/g, '_').replace(/^[^a-z]+/, '').slice(0, 48)
  return name || 'project'
}

/** Writes the registry: `pattern` at its root (the caller a server admin). */
async function registry($: $, write: string): Promise<{ ok: boolean; text: string }> {
  try {
    const r = await $.http.fetch(`${server}/api`, {
      method: 'POST',
      headers: { 'content-type': 'application/edn', accept: 'application/edn' },
      body: `{:pattern {:registry ${write}}}`,
    })
    return { ok: r.ok, text: r.text }
  } catch (err) {
    return { ok: false, text: err instanceof Error ? err.message : String(err) }
  }
}

/** Imports the session's folder as project `asked` (its folder's name by
 * default) and links the folder to the session's change. */
export async function init($: $, asked: string): Promise<Said> {
  if (!(await isImportable($, folder))) return { ok: false, text: `${folder || 'This folder'} is not one to import: start in a project's folder` }
  if (found.kind === 'down') {
    const s = await startServers($)
    if ('why' in s) return { ok: false, text: s.why }
    await refind($)
  }
  if (found.kind === 'project')
    return { ok: false, text: `This folder is CloDolt project ${found.name} already${found.isLinked ? '' : ': /clodolt link links it'}` }
  const name = asked ? projectName(asked) : projectName(folder)
  const made = await registry($, `{[nil {:project/name ${ednString(name)}}] ?registry}`)
  if (!made.ok) return { ok: false, text: `The registry did not take project ${name}: ${made.text}` }
  const imported = await cli($, ['import', folder], name)
  if (!imported.ok) return { ok: false, text: `Project ${name} is made, but the import failed:\n${imported.text}` }
  await refind($)
  const linked = await link($)
  return {
    ok: linked.ok,
    text: `${imported.text}\n${linked.text}`,
    ...(linked.ok
      ? {
          context: [
            `This folder is now CloDolt project ${name}, and a view of your change: change the code with the clodolt tools, ` +
              'not by editing files. CloDolt is its version control; `export` writes your change into the files here, ' +
              '`sync` reads edits made here into it.',
          ],
        }
      : {}),
  }
}

/** Makes the session's folder a view of the session's change. */
export async function link($: $): Promise<Said> {
  if (found.kind !== 'project') return { ok: false, text: 'No project lives in this folder: /clodolt init imports it' }
  const c = await current($)
  if (!c) return { ok: false, text: 'No change to link the folder to' }
  const r = await cli($, ['link', folder, c.id, '--server', `${server}/api`, '--project', found.name])
  await refind($)
  return r
}

function linkedOnly(): Said | null {
  if (found.kind !== 'project') return { ok: false, text: 'No project lives in this folder: /clodolt init imports it' }
  if (!found.isLinked) return { ok: false, text: 'This folder is no view of a change: /clodolt link links it' }
  return null
}

/** Writes the session's change into the folder: what it made differ. */
export async function exportChange($: $): Promise<Said> {
  const no = linkedOnly()
  if (no) return no
  const c = await current($)
  if (!c) return { ok: false, text: 'No change to export' }
  return cli($, ['checkout', c.id, folder])
}

/** Reads what was done in the folder into the change it is a view of. */
export async function syncFolder($: $): Promise<Said> {
  const no = linkedOnly()
  if (no) return no
  return cli($, ['sync', folder])
}
