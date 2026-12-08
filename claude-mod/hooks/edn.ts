// A reader of the EDN the CloDolt API answers, into plain values: a map is
// an object keyed by its keys' text (`:change/id`, a symbol's name, a
// string), vectors, lists and sets are arrays, keywords and symbols their
// text, `#inst` and `#uuid` their string, any other tagged value the value.

export type Edn = null | boolean | number | string | Edn[] | { [key: string]: Edn }

/** Reads the first value of `text`; throws on what is not EDN. */
export function readEdn(text: string): Edn {
  let i = 0
  const n = text.length
  const fail = (what: string): never => {
    throw new Error(`Not EDN: ${what} at ${i}`)
  }
  const skip = () => {
    while (i < n) {
      const c = text[i]!
      if (c === ';') while (i < n && text[i] !== '\n') i++
      else if (c === ' ' || c === ',' || c === '\n' || c === '\t' || c === '\r') i++
      else break
    }
  }
  const isDelimiter = (c: string) => ' ,\n\t\r()[]{}";'.includes(c)
  const token = () => {
    const start = i
    while (i < n && !isDelimiter(text[i]!)) i++
    return text.slice(start, i)
  }
  const many = (close: string): Edn[] => {
    const out: Edn[] = []
    for (;;) {
      skip()
      if (i >= n) fail(`no ${close}`)
      if (text[i] === close) {
        i++
        return out
      }
      const v = value()
      if (v !== DISCARDED) out.push(v as Edn)
    }
  }
  const DISCARDED = Symbol('discarded')
  const value = (): Edn | typeof DISCARDED => {
    skip()
    const c = text[i]
    if (c === undefined) return fail('nothing')
    if (c === '{') {
      i++
      const xs = many('}')
      const out: { [key: string]: Edn } = {}
      for (let k = 0; k + 1 < xs.length; k += 2) out[keyText(xs[k]!)] = xs[k + 1]!
      return out
    }
    if (c === '[' || c === '(') {
      i++
      return many(c === '[' ? ']' : ')')
    }
    if (c === '"') return str()
    if (c === '\\') {
      i++
      const t = token()
      return t.length === 1 ? t : ({ newline: '\n', space: ' ', tab: '\t', return: '\r' } as Record<string, string>)[t] ?? t
    }
    if (c === '#') {
      i++
      if (text[i] === '{') {
        i++
        return many('}')
      }
      if (text[i] === '_') {
        i++
        value()
        return DISCARDED
      }
      token()
      return value()
    }
    const t = token()
    if (t === '') return fail(`unexpected ${c}`)
    if (t === 'nil') return null
    if (t === 'true') return true
    if (t === 'false') return false
    if (/^[+-]?\d/.test(t)) {
      const x = Number(t.replace(/[NM]$/, ''))
      return Number.isNaN(x) ? t : x
    }
    return t
  }
  const str = (): string => {
    i++
    let out = ''
    for (;;) {
      if (i >= n) fail('no closing "')
      const c = text[i++]!
      if (c === '"') return out
      if (c !== '\\') {
        out += c
        continue
      }
      const e = text[i++]
      if (e === 'n') out += '\n'
      else if (e === 't') out += '\t'
      else if (e === 'r') out += '\r'
      else if (e === 'u') {
        out += String.fromCharCode(parseInt(text.slice(i, i + 4), 16))
        i += 4
      } else out += e ?? ''
    }
  }
  const v = value()
  return v === DISCARDED ? null : v
}

function keyText(k: Edn): string {
  return typeof k === 'string' ? k : JSON.stringify(k)
}

/** `s` as an EDN string. */
export function ednString(s: string): string {
  return JSON.stringify(s)
}

/** The map `x` is, or an empty one. */
export function asMap(x: Edn | undefined): { [key: string]: Edn } {
  return x && typeof x === 'object' && !Array.isArray(x) ? x : {}
}

/** The array `x` is, or an empty one. */
export function asList(x: Edn | undefined): Edn[] {
  return Array.isArray(x) ? x : []
}

/** The string `x` is, or undefined. */
export function asString(x: Edn | undefined): string | undefined {
  return typeof x === 'string' ? x : undefined
}
