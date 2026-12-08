// Text against text, line by line, as unified hunks: what /diff shows.

type Op = { op: ' ' | '-' | '+'; line: string }

/** The lines of `text`, without the empty one after a final newline. */
function linesOf(text: string): string[] {
  if (text === '') return []
  const ls = text.split('\n')
  if (ls[ls.length - 1] === '') ls.pop()
  return ls
}

/** The edit from `a` to `b`: a longest common subsequence between the
 * lines they share at both ends; past 4 million cells, the middle is
 * removed and added whole. */
function edit(a: string[], b: string[]): Op[] {
  let p = 0
  while (p < a.length && p < b.length && a[p] === b[p]) p++
  let q = 0
  while (q < a.length - p && q < b.length - p && a[a.length - 1 - q] === b[b.length - 1 - q]) q++
  const xs = a.slice(p, a.length - q)
  const ys = b.slice(p, b.length - q)
  const n = xs.length
  const m = ys.length
  const mid: Op[] = []
  if (n * m > 4_000_000) {
    for (const line of xs) mid.push({ op: '-', line })
    for (const line of ys) mid.push({ op: '+', line })
  } else {
    const w = m + 1
    const t = new Int32Array((n + 1) * w)
    for (let i = n - 1; i >= 0; i--)
      for (let j = m - 1; j >= 0; j--)
        t[i * w + j] = xs[i] === ys[j] ? t[(i + 1) * w + j + 1]! + 1 : Math.max(t[(i + 1) * w + j]!, t[i * w + j + 1]!)
    let i = 0
    let j = 0
    while (i < n || j < m) {
      if (i < n && j < m && xs[i] === ys[j]) {
        mid.push({ op: ' ', line: xs[i]! })
        i++
        j++
      } else if (j < m && (i === n || t[i * w + j + 1]! > t[(i + 1) * w + j]!)) {
        mid.push({ op: '+', line: ys[j++]! })
      } else {
        mid.push({ op: '-', line: xs[i++]! })
      }
    }
  }
  return [
    ...a.slice(0, p).map(line => ({ op: ' ' as const, line })),
    ...mid,
    ...a.slice(a.length - q).map(line => ({ op: ' ' as const, line })),
  ]
}

/** Text `a` against text `b` (absent: no file): unified hunks from the
 * first `@@`, with `context` lines around each change, and the lines
 * added and removed. */
export function unified(a: string | undefined, b: string | undefined, context = 3) {
  const ops = edit(linesOf(a ?? ''), linesOf(b ?? ''))
  const added = ops.filter(o => o.op === '+').length
  const removed = ops.filter(o => o.op === '-').length
  const changed = ops.flatMap((o, k) => (o.op === ' ' ? [] : [k]))
  const hunks: string[] = []
  let k = 0
  while (k < changed.length) {
    const start = Math.max(0, changed[k]! - context)
    let end = changed[k]!
    while (k < changed.length && changed[k]! <= end + 2 * context) end = changed[k++]!
    end = Math.min(ops.length - 1, end + context)
    const before = ops.slice(0, start)
    const oldStart = before.filter(o => o.op !== '+').length
    const newStart = before.filter(o => o.op !== '-').length
    const body = ops.slice(start, end + 1)
    const oldLen = body.filter(o => o.op !== '+').length
    const newLen = body.filter(o => o.op !== '-').length
    hunks.push(
      `@@ -${oldLen ? oldStart + 1 : oldStart},${oldLen} +${newLen ? newStart + 1 : newStart},${newLen} @@\n` +
        body.map(o => o.op + o.line).join('\n'),
    )
  }
  return { patch: hunks.join('\n'), added, removed }
}
