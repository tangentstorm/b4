// b4 trace notation: the text form, the binary form, and the roll engine.
// See doc/b4-trace.org.

// One cell value. `undefined` is `nil`: no value.
export type Num = number | undefined
export type Cell = Num | string
export type Arg = Cell | Cell[] | Node[] | Uint8Array
export interface Node { v: string, a: Arg[] }

// The state of a B4 machine. B4VM.snapshot() makes one.
export interface B4Snapshot {
  ram: Uint8Array
  ds: number[]
  cs: number[]
  ip: number
  vw: number
  st: number
  dbg: number
  ob: string[]
  semi: number | undefined   // the saved HERE of an open `:!label`
  labels: Record<string, number>
  fwds: { key: string, at: number }[]
}

// The verb table. The index of a verb is its opcode in the binary form,
// so only add verbs at the end. Each verb has a fixed list of arguments:
//   n value   s string   t name   L value list   K bytes
//   B block in brackets   F block that is flat on one line
// All other words are fixed words of the text form.
const TABLE: [string, string][] = [
  ['world', 'n in s B out s'], ['net', 'n B'], ['keyframe', 'after n K'],
  ['word', 's F'], ['at', 'n F'], ['host', 'B'],
  ['ds push', 'L'], ['ds pop', 'L'], ['ds was', 'L now L'],
  ['cs push', 'L'], ['cs pop', 'L'], ['cs was', 'L now L'],
  ['ob push', 'L'], ['ob pop', 'L'], ['ob was', 'L now L'],
  ['set', 'n from n to n'],
  ['ip', 'from n to n'], ['vw', 'from n to n'], ['st', 'from n to n'],
  ['dbg', 'from n to n'], ['semi', 'from n to n'],
  ['label', 't from n to n'], ['fwds', 'was L now L'],
  ['call', ''], ['ret', ''],
  ['once', ''], ['emit', 's'], ['read', 's'], ['op', 't L'], ['gives', 'B'],
  ['saw', 'n s'], ['print', 's'], ['fail', 's'], ['mem', 'n K'],
  ['ds short', ''], ['cs short', ''], ['knew', 'L L'], ['held', 't L'],
]
const SIG = new Map(TABLE.map(([v, s], code) => [v, { code, sig: s ? s.split(' ') : [] }]))
const isArg = (w: string): boolean => w.length === 1

function bad(msg: string): never { throw new Error(`bad trace: ${msg}`) }
function sigOf(v: string) { return SIG.get(v) ?? bad(`unknown verb ${v}`) }

export function node(v: string, ...a: Arg[]): Node { return { v, a } }

// -- values --------------------------------------------------------------

const f64 = new DataView(new ArrayBuffer(8))
function toBits(x: number): bigint { f64.setFloat64(0, x); return f64.getBigUint64(0) }
function fromBits(b: bigint): number { f64.setBigUint64(0, b); return f64.getFloat64(0) }

export function fmtNum(x: Num): string {
  if (x === undefined) return 'nil'
  if (Number.isNaN(x)) return 'nan'
  if (x === Infinity) return 'inf'
  if (x === -Infinity) return '-inf'
  if (Object.is(x, -0)) return '-0'
  if (!Number.isInteger(x)) return 'f#' + toBits(x).toString(16).toUpperCase().padStart(16, '0')
  return BigInt(x).toString(16).toUpperCase()
}

function parseNum(s: string): Num {
  switch (s) {
  case 'nil': return undefined
  case 'nan': return NaN
  case 'inf': return Infinity
  case '-inf': return -Infinity
  }
  if (/^f#[0-9A-F]{16}$/.test(s)) return fromBits(BigInt('0x' + s.slice(2)))
  if (!/^-?[0-9A-F]+$/.test(s)) bad(`not a value: ${s}`)
  return s[0] === '-' ? -Number(BigInt('0x' + s.slice(1))) : Number(BigInt('0x' + s))
}

// -- text form -----------------------------------------------------------

const BARE = /^[^\s"#[\]{}\x7f-\uffff]+$/
// JSON, with ASCII characters only
const quote = (s: string): string =>
  JSON.stringify(s).replace(/[\x7f-\uffff]/g, c => '\\u' + c.charCodeAt(0).toString(16).padStart(4, '0'))
const fmtCell = (c: Cell): string => typeof c === 'string' ? quote(c) : fmtNum(c)
const fmtHex = (b: Uint8Array): string =>
  Array.from(b, x => x.toString(16).toUpperCase().padStart(2, '0')).join('')

function flat(ns: Node[]): string {
  let s = ''
  ns.forEach((n, i) => {
    if (i) s += ns[i-1].v === 'once' ? ' ' : '  '
    s += fmtNode(n)
  })
  return s
}

function fmtNode(n: Node, pad = ''): string {
  const { sig } = sigOf(n.v)
  let i = 0, s = n.v
  for (const w of sig) {
    if (!isArg(w)) { s += ' ' + w; continue }
    const x = n.a[i++]
    if (w === 'n') s += ' ' + fmtNum(x as Num)
    else if (w === 's') s += ' ' + quote(x as string)
    else if (w === 't') s += ' ' + (BARE.test(x as string) ? x : quote(x as string))
    else if (w === 'L') s += ` [${(x as Cell[]).map(fmtCell).join(' ')}]`
    else if (w === 'K') s += ` #{${fmtHex(x as Uint8Array)}}`
    else {
      const ns = x as Node[], inner = pad + '  '
      if (n.v === 'world')
        s += ' [\n' + ns.map(k => inner + fmtNode(k, inner) + '\n').join('') + pad + ']'
      else if (n.v === 'word' && ns.some(k => k.v === 'at')) s += ` [\n${fmtTicks(ns, inner)}${pad}]`
      else if (w === 'B') s += ns.length ? ` [ ${flat(ns)} ]` : ' [ ]'
      else if (ns.length) s += '  ' + flat(ns)
    }
  }
  return s
}

// The body of a word that has ticks: one line for each tick. `end` closes
// the tick before it, so that the next entries belong to the word.
function fmtTicks(ns: Node[], pad: string): string {
  let s = '', run: Node[] = [], ticked = false
  const put = (): void => {
    if (run.length) s += pad + (ticked ? 'end  ' : '') + flat(run) + '\n'
    run = []
  }
  for (const n of ns) {
    if (n.v === 'at') { put(); s += pad + fmtNode(n) + '\n'; ticked = true }
    else run.push(n)
  }
  put()
  return s
}

export function formatTrace(ns: Node[]): string { return ns.map(n => fmtNode(n) + '\n').join('') }

export function parseTrace(src: string): Node[] {
  const re = /\s*(?:("[^"\\]*(?:\\[^][^"\\]*)*")|(#\{[0-9A-F]*\})|([[\]])|([^\s"[\]]+))/y
  const toks: string[] = []
  const end = src.trimEnd().length
  while (re.lastIndex < end) {
    const at = re.lastIndex, m = re.exec(src)
    if (!m) bad(`cannot read text at offset ${at}`)
    toks.push(m[1] ?? m[2] ?? m[3] ?? m[4])
  }
  let p = 0
  const next = (): string => p < toks.length ? toks[p++] : bad('unexpected end')
  const want = (w: string): void => { const t = next(); if (t !== w) bad(`expected ${w}, found ${t}`) }
  const str = (t: string): string => {
    if (t[0] !== '"') bad(`expected a string, found ${t}`)
    try { return JSON.parse(t) } catch { return bad(`not a string: ${t}`) }
  }
  const block = (): Node[] => {
    const ns: Node[] = []
    want('[')
    while (toks[p] !== ']') {
      if (toks[p] === 'end') p++
      else ns.push(one())
    }
    p++
    return ns
  }
  const run = (): Node[] => {
    const ns: Node[] = []
    while (p < toks.length && !['word', 'at', 'end', ']'].includes(toks[p])) ns.push(one())
    return ns
  }
  const one = (): Node => {
    let v = next()
    if (!SIG.has(v) && SIG.has(`${v} ${toks[p]}`)) v += ' ' + next()
    const a: Arg[] = []
    for (const w of sigOf(v).sig) {
      if (!isArg(w)) want(w)
      else if (w === 'n') a.push(parseNum(next()))
      else if (w === 's') a.push(str(next()))
      else if (w === 't') { const t = next(); a.push(t[0] === '"' ? str(t) : BARE.test(t) ? t : bad(`not a name: ${t}`)) }
      else if (w === 'L') {
        const cs: Cell[] = []
        want('[')
        for (let t = next(); t !== ']'; t = next()) cs.push(t[0] === '"' ? str(t) : parseNum(t))
        a.push(cs)
      }
      else if (w === 'K') {
        const t = next()
        if (!t.startsWith('#{') || t.length % 2 === 0) bad(`not a byte string: ${t.slice(0, 20)}`)
        a.push(Uint8Array.from(t.slice(2, -1).match(/../g) ?? [], h => parseInt(h, 16)))
      }
      else a.push(w === 'B' || (v === 'word' && toks[p] === '[') ? block() : run())
    }
    return { v, a }
  }
  const res: Node[] = []
  while (p < toks.length) res.push(one())
  return res
}

// -- binary form ---------------------------------------------------------
// One byte for each verb, then varint arguments. A value is a varint too:
// an even code is an integer (zigzag), an odd code is one of the tags below.

const MAGIC = [0x42, 0x34, 0x54, 1] // "B4T", version 1
const NIL = 1, NAN = 3, INF = 5, NINF = 7, NZERO = 9, F64 = 11, STR = 13

export function encodeTrace(ns: Node[]): Uint8Array {
  let buf = new Uint8Array(1024), len = 0
  const byte = (b: number): void => {
    if (len === buf.length) { const b2 = new Uint8Array(len * 2); b2.set(buf); buf = b2 }
    buf[len++] = b
  }
  const uint = (x: number): void => {
    while (x > 127) { byte(x % 128 + 128); x = Math.floor(x / 128) }
    byte(x)
  }
  const big = (x: bigint): void => {
    while (x > 127n) { byte(Number(x & 127n) | 128); x >>= 7n }
    byte(Number(x))
  }
  const num = (x: Num): void => {
    if (x === undefined) uint(NIL)
    else if (Number.isNaN(x)) uint(NAN)
    else if (x === Infinity) uint(INF)
    else if (x === -Infinity) uint(NINF)
    else if (Object.is(x, -0)) uint(NZERO)
    else if (!Number.isInteger(x)) { uint(F64); big(toBits(x)) }
    else if (Math.abs(x) < 2 ** 50) uint((x < 0 ? -2 * x - 1 : 2 * x) * 2)
    else { const n = BigInt(x); big((n < 0n ? -2n * n - 1n : 2n * n) * 2n) }
  }
  const str = (s: string): void => { // UTF-16 units: keeps lone surrogates
    uint(s.length)
    for (let i = 0; i < s.length; i++) uint(s.charCodeAt(i))
  }
  const block = (ns: Node[]): void => { uint(ns.length); ns.forEach(put) }
  const put = (n: Node): void => {
    const { code, sig } = sigOf(n.v)
    byte(code)
    sig.filter(isArg).forEach((w, i) => {
      const x = n.a[i]
      if (w === 'n') num(x as Num)
      else if (w === 's' || w === 't') str(x as string)
      else if (w === 'L') {
        uint((x as Cell[]).length)
        for (const c of x as Cell[]) if (typeof c === 'string') { uint(STR); str(c) } else num(c)
      }
      else if (w === 'K') { uint((x as Uint8Array).length); (x as Uint8Array).forEach(byte) }
      else block(x as Node[])
    })
  }
  MAGIC.forEach(byte)
  ns.forEach(put)
  return buf.slice(0, len)
}

export function decodeTrace(buf: Uint8Array): Node[] {
  let p = 0
  const byte = (): number => p < buf.length ? buf[p++] : bad('unexpected end')
  const big = (): bigint => {
    let x = 0n, sh = 0n, b: number
    do { b = byte(); x |= BigInt(b & 127) << sh; sh += 7n } while (b > 127)
    return x
  }
  const uint = (): number => {
    let x = 0, m = 1, b: number
    do { b = byte(); x += (b & 127) * m; m *= 128 } while (b > 127)
    return x
  }
  const str = (): string => {
    let s = ''
    for (let n = uint(); n > 0; n--) s += String.fromCharCode(uint())
    return s
  }
  const cell = (): Cell => {
    const c = big()
    if (c % 2n === 0n) { const z = c / 2n; return Number(z % 2n ? -(z + 1n) / 2n : z / 2n) }
    switch (Number(c)) {
    case NIL: return undefined
    case NAN: return NaN
    case INF: return Infinity
    case NINF: return -Infinity
    case NZERO: return -0
    case F64: return fromBits(big())
    case STR: return str()
    default: return bad(`unknown value code ${c}`)
    }
  }
  const list = <T,>(f: () => T): T[] => {
    const res: T[] = []
    for (let n = uint(); n > 0; n--) res.push(f())
    return res
  }
  const one = (): Node => {
    const code = byte(), row = TABLE[code] ?? bad(`unknown verb code ${code}`)
    const a = sigOf(row[0]).sig.filter(isArg).map((w): Arg => {
      if (w === 'n') { const c = cell(); return typeof c === 'string' ? bad('expected a value') : c }
      if (w === 's' || w === 't') return str()
      if (w === 'L') return list(cell)
      if (w === 'K') {
        const n = uint()
        if (n > buf.length - p) bad('unexpected end')
        p += n
        return buf.slice(p - n, p)
      }
      return list(one)
    })
    return { v: row[0], a }
  }
  MAGIC.forEach(b => { if (byte() !== b) bad('not a B4 trace, or an unknown version') })
  const res: Node[] = []
  while (p < buf.length) res.push(one())
  return res
}

// -- roll engine ---------------------------------------------------------

export function cloneState(s: B4Snapshot): B4Snapshot {
  return { ...s, ram: new Uint8Array(s.ram), ds: [...s.ds], cs: [...s.cs], ob: [...s.ob],
           labels: { ...s.labels }, fwds: s.fwds.map(f => ({ ...f })) }
}

type StackName = 'ds' | 'cs' | 'ob'
type Scalar = 'ip' | 'vw' | 'st' | 'dbg' | 'semi'
const SCALARS: Scalar[] = ['ip', 'vw', 'st', 'dbg', 'semi']

export function same(a: Cell[], b: Cell[]): boolean {
  return a.length === b.length && a.every((x, i) => Object.is(x, b[i]))
}

export const nameList = (s: Pick<B4Snapshot, 'labels'>): Cell[] => Object.entries(s.labels).flat()
export const fwdList = (s: Pick<B4Snapshot, 'fwds'>): Cell[] => s.fwds.flatMap(f => [f.key, f.at])

// Apply entries in order. This changes the state `s`.
export function forward(s: B4Snapshot, ns: Node[]): void {
  for (const { v, a } of ns) {
    const [k, w] = v.split(' ')
    if (w === 'short') continue
    if (w) {
      const key = k as StackName, st = s[key] as Cell[]
      if (w === 'push') for (const x of a[0] as Cell[]) st.push(x)
      else if (w === 'pop') st.length = Math.max(0, st.length - (a[0] as Cell[]).length)
      else (s as any)[key] = [...a[1] as Cell[]]
    }
    else if (v === 'set') s.ram[a[0] as number] = a[2] as number
    else if (SCALARS.includes(v as Scalar)) (s as any)[v] = a[1]
    else if (v === 'label') {
      if (a[2] === undefined) delete s.labels[a[0] as string]
      else s.labels[a[0] as string] = a[2] as number
    }
    else if (v === 'fwds') {
      const l = a[1] as Cell[]
      s.fwds = []
      for (let i = 0; i < l.length; i += 2) s.fwds.push({ key: l[i] as string, at: l[i+1] as number })
    }
    else if (v === 'op') s.ds.length = Math.max(0, s.ds.length - (a[1] as Cell[]).length)
    else if (v === 'mem') { s.ram = new Uint8Array(a[0] as number); s.ram.set(a[1] as Uint8Array) }
    else if (v !== 'knew' && v !== 'held') for (const x of a) // enter the blocks: word, at, host, gives
      if (Array.isArray(x)) forward(s, x as Node[])
  }
}

// The mechanical inverse: reverse the order, and swap old and new.
export function inverse(ns: Node[]): Node[] {
  return ns.map(({ v, a }): Node => {
    if (v.endsWith(' push')) return node(v.replace('push', 'pop'), a[0])
    if (v.endsWith(' pop')) return node(v.replace('pop', 'push'), a[0])
    if (v.endsWith(' was') || v === 'fwds' || SCALARS.includes(v as Scalar)) return node(v, a[1], a[0])
    if (v === 'set' || v === 'label') return node(v, a[0], a[2], a[1])
    if (v === 'call') return node('ret')
    if (v === 'ret') return node('call')
    if (v === 'op') return node('ds push', a[1])
    if (v === 'knew' || v === 'held') return node(v, ...a)
    if (v === 'mem') bad('a keyframe has no inverse')
    return node(v, ...a.map(x => // the blocks: word, at, host, gives
      Array.isArray(x) ? inverse(x as Node[]) : x))
  }).reverse()
}

export function backward(s: B4Snapshot, ns: Node[]): void { forward(s, inverse(ns)) }

// -- differences ---------------------------------------------------------

export function diffRam(a: Uint8Array, b: Uint8Array): Node[] {
  const res: Node[] = []
  for (let i = 0; i < b.length; i++) if (a[i] !== b[i]) res.push(node('set', i, a[i], b[i]))
  return res
}

// `low` is the lowest depth that was used: cells above it were popped,
// even when the same value was pushed again.
export function diffStack(k: StackName, a: Cell[], b: Cell[], low = Infinity): Node[] {
  let n = 0
  const max = Math.min(a.length, b.length, low)
  while (n < max && Object.is(a[n], b[n])) n++
  const res: Node[] = []
  if (n < a.length) res.push(node(`${k} pop`, a.slice(n)))
  if (n < b.length) res.push(node(`${k} push`, b.slice(n)))
  return res
}

// The order of the labels is part of the state (/p shows it). So labels
// after the first difference in the order are removed and added again.
export function diffNames(a: B4Snapshot, b: B4Snapshot): Node[] {
  const ka = Object.keys(a.labels), kb = Object.keys(b.labels), res: Node[] = []
  let n = 0
  for (; n < ka.length && ka[n] === kb[n]; n++) {
    const x = a.labels[ka[n]], y = b.labels[ka[n]]
    if (x !== y) res.push(node('label', ka[n], x, y))
  }
  for (const k of ka.slice(n).reverse()) res.push(node('label', k, a.labels[k], undefined))
  for (const k of kb.slice(n)) res.push(node('label', k, undefined, b.labels[k]))
  const fa = fwdList(a), fb = fwdList(b)
  if (!same(fa, fb)) res.push(node('fwds', fa, fb))
  return res
}

type Scalars = Pick<B4Snapshot, Scalar>
export function diffScalars(a: Scalars, b: Scalars): Node[] {
  return SCALARS.filter(k => !Object.is(a[k], b[k])).map(k => node(k, a[k], b[k]))
}

// The collapsed difference: one old and one new for each address or stack.
export function diffNet(a: B4Snapshot, b: B4Snapshot): Node[] {
  const res: Node[] = []
  for (const k of ['ds', 'cs', 'ob'] as StackName[])
    if (!same(a[k], b[k])) res.push(node(`${k} was`, [...a[k]], [...b[k]]))
  return [...res, ...diffRam(a.ram, b.ram), ...diffNames(a, b), ...diffScalars(a, b)]
}

// -- keyframes -----------------------------------------------------------

const blank = (size: number): B4Snapshot => ({
  ram: new Uint8Array(size), ds: [], cs: [], ob: [], labels: {}, fwds: [],
  ip: 0x100, vw: 4, st: 0, dbg: 0, semi: undefined })

export function packState(s: B4Snapshot): Uint8Array {
  let n = s.ram.length
  while (n > 0 && s.ram[n-1] === 0) n--
  return encodeTrace([node('mem', s.ram.length, s.ram.slice(0, n)),
                      ...diffNet({ ...blank(0), ram: s.ram }, s)])
}

export function unpackState(b: Uint8Array): B4Snapshot {
  const s = blank(0)
  forward(s, decodeTrace(b))
  return s
}
