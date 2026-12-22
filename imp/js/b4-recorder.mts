// b4 recorder: two-level recording, time travel, and edit-and-rerun.
// See doc/b4-trace.org.

import type { B4VM, B4Recording } from './b4.mjs'
import {
  type B4Snapshot, type Cell, type Node, node, same, cloneState, forward, backward,
  diffNet, diffRam, diffStack, diffNames, diffScalars, nameList, fwdList, packState, unpackState,
  formatTrace, parseTrace, encodeTrace, decodeTrace,
} from './b4-trace.mjs'

const CL = 157, RT = 158

export interface B4RecorderOptions {
  ticks?: boolean     // record each op of a command (default: true)
  keyEvery?: number   // worlds between two keyframes (default: 64)
}

// One log entry: `node` is the `world` entry, `net` the entries of its net.
export interface B4World { node: Node, net: Node[] }

export type EditResult = { ok: true } | {
  ok: false
  world: number    // the world that was not made
  reason: string
  rest: string[]   // the lines that did not run, from that world on
}

// Replay asked for something that is not the next recorded input.
export class ReplayStop extends Error {}

interface Effect { name: string, args: Cell[], gives: Node[] }
interface Rerun { line: string, step: boolean, host: Node[] }

// the scalars of a snapshot, and the vm field for each
const SPY = { ip: 'ip', vw: 'vw', st: 'st', dbg: 'dbg', semi: 'onSemi' } as const
type Scalars = Pick<B4Snapshot, keyof typeof SPY>

const HOST_OUTPUT = ['io.S', '/C', '/q'] // these give no input to the program

export class B4Recorder implements B4Recording {
  readonly vm: B4VM
  readonly ticks: boolean
  readonly keyEvery: number
  worlds: B4World[] = []
  pos = 0                                  // the current world
  private keys = new Map<number, B4Snapshot>()
  private shadow: B4Snapshot               // the state at the last flush
  private body: Node[] | null = null       // the open world
  private cur: Node[] = []                 // where new entries go
  private word_: Node[] | null = null      // the open word
  private outs: string[] = []
  private inTick = false
  private notes: Node[] | null = null      // not null: a host effect runs
  private seen = new Set<number>()         // the memory that the effect read
  private named = false                    // the effect used the labels
  private held = new Map<string, Cell[]>() // other state that the effect used
  private wrote = new Set<string>()        // the scalars that the effect set
  private frame: { base: number, entry: Node, touch: number, last: Node[] | null, clean: boolean } | null = null
  private queue: Effect[] | null = null    // not null: replay

  constructor(vm: B4VM, opts: B4RecorderOptions = {}) {
    if (vm.rec) throw new Error('this vm already has a recorder')
    this.vm = vm
    this.ticks = opts.ticks ?? true
    this.keyEvery = opts.keyEvery ?? 64
    if (!(Number.isInteger(this.keyEvery) && this.keyEvery > 0)) throw new Error('keyEvery must be 1 or more')
    this.shadow = vm.snapshot()
    this.keys.set(0, cloneState(this.shadow))
    this.resetLows()
    vm.rec = this
  }

  detach(): void { this.idle(); if (this.vm.rec === this) this.vm.rec = null }

  get stopped(): boolean { return this.stop !== null }
  private stop: ReplayStop | null = null

  private idle(): void { if (this.body || this.queue) throw new Error('the recorder is busy') }

  // -- the log -----------------------------------------------------------

  nodes(): Node[] {
    const res: Node[] = []
    const key = (n: number): void => {
      const s = this.keys.get(n)
      if (s) res.push(node('keyframe', n, packState(s)))
    }
    key(0)
    this.worlds.forEach((w, i) => { res.push(w.node, node('net', i + 1, w.net)); key(i + 1) })
    return res
  }
  text(): string { return formatTrace(this.nodes()) }
  bytes(): Uint8Array { return encodeTrace(this.nodes()) }

  // Load a log. The vm goes to the last world. A bad log changes nothing.
  static load(vm: B4VM, src: string | Uint8Array, opts: B4RecorderOptions = {}): B4Recorder {
    const ns = typeof src === 'string' ? parseTrace(src) : decodeTrace(src)
    const keys = new Map<number, B4Snapshot>(), worlds: B4World[] = []
    for (let i = 0; i < ns.length; i++) {
      const { v, a } = ns[i], n = a[0] as number
      if (v === 'keyframe' && n === worlds.length) keys.set(n, unpackState(a[1] as Uint8Array))
      else if (v === 'world' && n === worlds.length + 1 && ns[i+1]?.v === 'net' && ns[i+1].a[0] === n)
        worlds.push({ node: ns[i], net: ns[++i].a[1] as Node[] })
      else throw new Error(`bad trace: ${v} ${n} is out of place`)
    }
    if (!keys.has(0)) throw new Error('bad trace: no keyframe after 0')
    const size = keys.get(0)!.ram.length
    if (size !== vm.ram.length) throw new Error(`the trace needs ${size} bytes of memory`)
    const rec = new B4Recorder(vm, opts)
    rec.keys = keys
    rec.worlds = worlds
    rec.shadow = cloneState(keys.get(0)!)
    rec.jump(worlds.length)
    return rec
  }

  // -- time travel -------------------------------------------------------

  // The state after world n. This does not change the vm.
  stateAt(n: number): B4Snapshot {
    if (!(Number.isInteger(n) && n >= 0 && n <= this.worlds.length)) throw new Error(`no world ${n}`)
    let from = this.pos, best = this.shadow
    for (const [k, s] of this.keys)
      if (Math.abs(n - k) < Math.abs(n - from)) { from = k; best = s }
    const s = cloneState(best)
    while (from < n) forward(s, this.worlds[from++].net)
    while (from > n) backward(s, this.worlds[--from].net)
    return s
  }

  // Go to world n. No code runs, and nothing is printed.
  jump(n: number): void {
    this.idle()
    const s = this.stateAt(n)
    this.vm.restore(s)
    this.shadow = s
    this.pos = n
    this.resetLows()
  }

  private truncate(n: number): void {
    this.worlds.length = n
    for (const k of [...this.keys.keys()]) if (k > n) this.keys.delete(k)
  }

  // Replace the input line of world n, drop the log from there, and run
  // the new line and the old lines after it. The host is not called:
  // recorded input is used in order, and nothing is printed. The replay
  // stops when the program asks for something that was not recorded.
  edit(n: number, line: string): EditResult {
    this.idle()
    if (!(Number.isInteger(n) && n >= 1 && n <= this.worlds.length)) throw new Error(`no world ${n}`)
    const old = this.worlds.slice(n - 1)
    const todo = old.map((w): Rerun => {
      const body = w.node.a[2] as Node[]
      return { line: w.node.a[1] as string,
               step: w.node.a[1] === '' && body.some(k => k.v === 'word' && k.a[0] === '/s'),
               host: body.filter(k => k.v === 'host').flatMap(k => k.a[0] as Node[]) }
    })
    todo[0] = { ...todo[0], line, step: false }
    this.jump(n - 1)
    this.truncate(n - 1)
    this.queue = effectsOf(old.map(w => w.node))
    try {
      for (let i = 0; i < todo.length; i++) {
        const t = todo[i]
        try {
          if (t.host.length) this.perform(t.host)
          if (t.step) this.vm.step()
          else this.line(t.line, () => { this.vm._b4i(t.line) })
        } catch (e) {
          if (e instanceof ReplayStop)
            return { ok: false, world: n + i, reason: e.message,
                     rest: todo.slice(i).map(r => r.step ? '/s' : r.line) }
          // another error is part of the world (see `fail`), as it was live
        }
      }
      return { ok: true }
    } finally { this.queue = null; this.stop = null }
  }

  // Do what the entries say to the live vm, if they fit its state.
  private perform(ns: Node[]): void {
    const s = this.vm._snapshot()
    for (const n of ns) {
      const l = n.v === 'op' ? n.a[1] as Cell[] : n.a[0] as Cell[]
      const st = n.v === 'op' || n.v === 'ds pop' ? s.ds : n.v === 'cs pop' ? s.cs : n.v === 'ob pop' ? s.ob : null
      if (st && !(st.length >= l.length && same(st.slice(st.length - l.length), l)))
        this.halt('the stack does not match the recorded input')
      if (n.v === 'saw') {
        const [at, text] = n.a as [number, string]
        for (let i = 0; i < text.length; i++) {
          if (s.ram[at + i] !== text.charCodeAt(i))
            this.halt(`the memory at ${at.toString(16).toUpperCase()} is not the recorded ${JSON.stringify(text)}`)
          this.vm._sees?.(at + i)
        }
      }
      if (n.v === 'ds short' || n.v === 'cs short') {
        const k = n.v === 'ds short' ? 'ds' : 'cs'
        if (s[k].length) this.halt(`${k} has more cells than the recorded input`)
        this.vm[k === 'ds' ? '_dlow' : '_clow'] = -1
      }
      if (n.v === 'knew') {
        if (!same(nameList(s), n.a[0] as Cell[]) || !same(fwdList(s), n.a[1] as Cell[]))
          this.halt('the labels do not match the recorded input')
        this.named = true
      }
      if (n.v === 'held') {
        const [k, want] = n.a as [string, Cell[]]
        if (!same(k === 'ob' ? s.ob : [s[k as 'ip']], want))
          this.halt(`${k} does not match the recorded input`)
        this.held.set(k, want)
      }
      if (n.v in SPY) this.wrote.add(n.v)
      if (st === s.ds) this.vm._dlow = Math.min(this.vm._dlow, s.ds.length - l.length)
      if (st === s.cs) this.vm._clow = Math.min(this.vm._clow, s.cs.length - l.length)
      if (n.v === 'set') this.vm._wrote?.add(n.a[0] as number)
      if (n.v === 'print') this.print(n.a[0] as string)
      if (n.v === 'read') this.notes?.push(n)
      forward(s, [n])
    }
    this.vm._restore(s)
  }

  private halt(why: string): never { throw this.stop = new ReplayStop(why) }

  // -- the hooks that the vm calls ---------------------------------------

  // Run one input line as one world.
  line(line: string, run: () => void): void {
    if (this.body) { // a handler that calls b4i: part of its effect
      this.named = true
      return run()
    }
    const base = this.begin()
    try { run() }
    catch (e) {
      if (this.stop) this.abort(base)
      else this.finish(base, line, e)
      throw e
    }
    this.finish(base, line)
  }

  private begin(): B4Snapshot {
    this.truncate(this.pos)
    const base = cloneState(this.shadow)
    const host: Node[] = []
    // the host can change the vm between two lines
    this.resetLows()
    this.flushAll(host)
    this.flushOb(host)
    host.push(...this.flushScalars())
    this.outs = []
    this.body = host.length ? [node('host', host)] : []
    return base
  }

  private finish(base: B4Snapshot, line: string, error?: unknown): void {
    // a line with no words can still print the output that waits
    if (!this.word_ && !same(this.shadow.ob, this.vm.ob)) this.word('')
    this.closeWord()
    if (error !== undefined) {
      if (!this.word_) this.word('')
      this.word_!.push(node('fail', error instanceof Error ? error.message : String(error)))
    }
    const n = this.pos + 1
    this.worlds.push({ node: node('world', n, line, this.body!, this.outs.join('\n')),
                       net: diffNet(base, this.shadow) })
    if (n % this.keyEvery === 0) this.keys.set(n, cloneState(this.shadow))
    this.pos = n
    this.close()
  }

  private abort(base: B4Snapshot): void {
    this.vm.restore(base)
    this.shadow = base
    this.resetLows()
    this.close()
  }

  private close(): void {
    this.body = this.word_ = this.frame = this.notes = null
    this.inTick = false
    this.vm._wrote = this.vm._sees = this.vm._holds = null
  }

  word(tok: string): void {
    if (this.notes || !this.body) return
    this.closeWord()
    this.cur = this.word_ = []
    this.body.push(node('word', tok, this.word_))
  }

  private closeWord(): void {
    this.frame = null
    if (!this.word_) return
    this.flushAll(this.word_)
    this.flushOb(this.word_)
    this.word_.push(...this.flushScalars())
  }

  print(msg: string): void {
    if (this.body) this.outs.push(msg)
    this.notes?.push(node('print', msg))
    if (!this.queue) this.vm.out(msg)
  }

  // Run one op.
  tick(run: () => void): void {
    if (this.notes) return run()
    if (!this.body) { // the host steps the vm: the same as /s, but no line
      const base = this.begin()
      this.word('/s')
      try { this.tick(run) }
      catch (e) {
        if (this.stop) this.abort(base)
        else this.finish(base, '', e)
        throw e
      }
      return this.finish(base, '')
    }
    if (!this.ticks || !this.word_) return run()
    const vm = this.vm, at = vm.ip, op = vm.ram[at], es: Node[] = []
    this.cur = es
    this.inTick = true
    vm._wrote = new Set()
    try { run() }
    finally {
      const f = this.frame
      if (f) {
        // clean: this op is `rt`, and it is the first to use the frame
        f.clean = op === RT && f.touch === 0 && vm._clow < f.base + 2
        f.last = es
      }
      this.flushStacks(es)
      this.flushWrites(es)
      if (op === CL || (op > 0 && op < 0x20)) es.push(node('call'))
      if (op === RT) es.push(node('ret'))
      vm._wrote = null
      this.inTick = false
      this.cur = this.word_
      this.word_.push(node('at', at, es))
    }
  }

  // imrun has pushed its frame: the old ip, and a 0 that stops the run.
  enter(): void {
    if (!this.ticks || this.notes || !this.word_) return
    this.flushStacks(this.word_)
    this.frame = { base: this.vm.cs.length - 2, entry: this.word_[this.word_.length-1],
                   touch: 0, last: null, clean: false }
  }

  // imrun is done. When only the last `rt` used the frame, the frame is
  // the call and the return of the word itself. Then the log leaves it out.
  leave(): void {
    const f = this.frame
    this.frame = null
    if (!f || !f.clean || !f.last || this.vm.dbg || this.vm.cs.length !== f.base) return
    this.word_!.splice(this.word_!.indexOf(f.entry), 1)
    f.last.splice(f.last.findIndex(n => n.v === 'cs pop'), 1)
    this.flushStacks([])
  }

  // Run something that touches the host. `skip` is what replay does in
  // its place. With no `skip`, replay uses the recorded input.
  effect(verb: 'emit' | 'op', name: string, run: () => void, skip?: () => void): void {
    if (this.notes || !this.body || !this.word_) return run()
    const vm = this.vm, into = this.cur
    if (this.inTick) { this.flushStacks(into); this.flushWrites(into) }
    else this.flushAll(into)
    const act = !this.queue ? run : skip ?? (() => this.replay(name))
    if (verb === 'emit') {
      try { act() }
      finally {
        this.flushAll(into)
        if (run === skip) { // the vm only adds one character: no need to compare all
          const more = vm.ob.slice(this.shadow.ob.length)
          into.push(node('ob push', more))
          this.shadow.ob.push(...more)
        }
        else this.flushOb(into)
        into.push(node('once'), node('emit', name))
      }
      return
    }
    const before = { ob: [...vm.ob], ...vm.scalars() }, notes: Node[] = [], wrote = vm._wrote
    const old = this.shadow, names = [nameList(old), fwdList(old)]
    this.notes = notes
    this.named = false
    this.seen = new Set()
    this.held = new Map()
    this.wrote = new Set()
    vm._wrote = new Set()
    // a byte that the effect wrote itself is not a part of the request
    vm._sees = a => {
      if (old.ram[a] !== undefined && !vm._wrote!.has(a) && vm.ram[a] === old.ram[a]) this.seen.add(a)
    }
    vm._holds = (...what) => {
      for (const k of what) {
        if (k === 'ds') vm._dlow = -1      // all of the stack, and its depth
        else if (k === 'cs') vm._clow = -1
        else if (k === 'names') this.named = true
        else this.held.set(k, before.ob)
      }
    }
    const unspy = act === run ? this.spy(before) : null // a replay marks these in perform
    let error: unknown
    try { act() }
    catch (e) { if (this.stop) throw e; error = e; throw e }
    finally {
      unspy?.()
      vm._sees = vm._holds = null
      const es: Node[] = [], saw = this.sawRuns()
      const dshort = vm._dlow < 0, cshort = vm._clow < 0
      this.flushAll(es, true)
      let args: Cell[] = []
      if (es[0]?.v === 'ds pop') args = es.shift()!.a[0] as Cell[]
      if (cshort) es.splice(es.findIndex(n => n.v === 'cs pop') + 1, 0, node('cs short'))
      if (this.named) notes.unshift(node('knew', ...names))
      es.unshift(...(dshort ? [node('ds short')] : []), ...saw,
                 ...Array.from(this.held, ([k, l]) => node('held', k, l)), ...notes)
      this.flushOb(es)
      es.push(...this.scalarWrites(before, into))
      if (error !== undefined) es.push(node('fail', error instanceof Error ? error.message : String(error)))
      into.push(node('once'), node('op', name, args))
      if (es.length) into.push(node('gives', es))
      this.notes = null
      vm._wrote = wrote
    }
  }

  // Watch the scalar fields of the vm, also when a handler uses them directly.
  // A value that is read before it is set is part of the request.
  private spy(before: Scalars): () => void {
    const vm = this.vm
    const undo = (Object.keys(SPY) as (keyof typeof SPY)[]).map(k => {
      const field = SPY[k]
      let x: any = vm[field]
      const opts = { configurable: true, enumerable: true }
      Object.defineProperty(vm, field, { ...opts,
        get: () => { if (!this.wrote.has(k)) this.held.set(k, [before[k]]); return x },
        set: y => { this.wrote.add(k); x = y } })
      return () => { Object.defineProperty(vm, field, { ...opts, writable: true, value: x }) }
    })
    return () => undo.forEach(f => f())
  }

  // One entry for each scalar that was set, even to the same value.
  // `into` first gets the change up to the effect. So all entries for a
  // scalar follow each other, and the log can roll both ways.
  private scalarWrites(before: Scalars, into: Node[]): Node[] {
    const now = this.vm.scalars()
    return (Object.keys(SPY) as (keyof typeof SPY)[])
      .filter(k => this.wrote.has(k)).map(k => {
        if (!Object.is(this.shadow[k], before[k])) into.push(node(k, this.shadow[k], before[k]))
        Object.assign(this.shadow, { [k]: now[k] })
        return node(k, before[k], now[k])
      })
  }

  private replay(name: string): void {
    const e = this.queue![0]
    if (!e) this.halt(`the program asks for ${name}, but there is no more recorded input`)
    if (e.name !== name) this.halt(`the program asks for ${name}, but the recorded input is for ${e.name}`)
    this.perform([node('op', name, e.args), ...e.gives])
    this.queue!.shift()
    const fail = e.gives.find(n => n.v === 'fail')
    if (fail) throw new Error(fail.a[0] as string)
  }

  // A handler tells what it read from the host.
  read(text: string): void { if (!this.queue) this.notes?.push(node('read', text)) }

  // The bytes that the effect read, as they were before the effect.
  // Neighbor bytes are one entry.
  private sawRuns(): Node[] {
    const res: Node[] = [], ram = this.shadow.ram
    let end = -1
    for (const a of [...this.seen].sort((x, y) => x - y)) {
      if (a !== end) res.push(node('saw', a, ''))
      const n = res[res.length-1]
      n.a[1] = n.a[1] as string + String.fromCharCode(ram[a])
      end = a + 1
    }
    return res
  }

  // -- differences since the last flush ----------------------------------

  // Each flush ends here, so no use of the frame is missed.
  private resetLows(): void {
    if (this.frame && this.vm._clow < this.frame.base + 2) this.frame.touch++
    this.vm._dlow = this.vm.ds.length
    this.vm._clow = this.vm.cs.length
  }

  // Inside one op, all cells below the low mark are unchanged.
  private flushStacks(into: Node[]): void {
    const go = (k: 'ds' | 'cs', low: number): void => {
      const a = this.shadow[k], b = this.vm[k], n = Math.max(0, Math.min(low, a.length, b.length))
      if (n < a.length) into.push(node(`${k} pop`, a.slice(n)))
      if (n < b.length) into.push(node(`${k} push`, b.slice(n)))
      a.length = n
      for (let i = n; i < b.length; i++) a.push(b[i])
    }
    go('ds', this.vm._dlow)
    go('cs', this.vm._clow)
    this.resetLows()
  }

  // Record the noted writes. `all` also keeps a write of the same value.
  private flushWrites(into: Node[], all = false): void {
    const old = this.shadow.ram, ram = this.vm.ram
    for (const a of this.vm._wrote ?? []) {
      if (ram[a] === undefined || (!all && ram[a] === old[a])) continue
      into.push(node('set', a, old[a], ram[a]))
      old[a] = ram[a]
    }
    if (this.vm._wrote) this.vm._wrote = new Set()
  }

  private flushAll(into: Node[], all = false): void {
    const s = this.shadow, vm = this.vm
    if (vm.ram.length !== s.ram.length) throw new Error('the size of the memory changed during a recording')
    const cs = diffStack('cs', s.cs, vm.cs, vm._clow)
    into.push(...diffStack('ds', s.ds, vm.ds, vm._dlow), ...cs)
    // a handler can also change vm.cs directly
    if (cs[0]?.v === 'cs pop') vm._clow = Math.min(vm._clow, s.cs.length - (cs[0].a[0] as Cell[]).length)
    s.ds = [...vm.ds]
    s.cs = [...vm.cs]
    this.resetLows()
    this.flushWrites(into, all)
    for (const n of diffRam(s.ram, vm.ram)) into.push(n)
    s.ram.set(vm.ram)
    const names = vm.names()
    into.push(...diffNames(s, { ...s, ...names }))
    s.labels = names.labels
    s.fwds = names.fwds
  }

  private flushOb(into: Node[]): void {
    into.push(...diffStack('ob', this.shadow.ob, this.vm.ob))
    this.shadow.ob = [...this.vm.ob]
  }

  private flushScalars(): Node[] {
    const now = this.vm.scalars(), res = diffScalars(this.shadow, now)
    Object.assign(this.shadow, now)
    return res
  }
}

// The recorded input, in order: each host effect that can give input.
function effectsOf(ns: Node[]): Effect[] {
  const res: Effect[] = []
  ns.forEach((n, i) => {
    if (n.v === 'op' && !HOST_OUTPUT.includes(n.a[0] as string)) {
      const g = ns[i+1]
      res.push({ name: n.a[0] as string, args: n.a[1] as Cell[],
                 gives: g?.v === 'gives' ? g.a[0] as Node[] : [] })
    }
    else if (n.v === 'world') res.push(...effectsOf(n.a[2] as Node[]))
    else if (n.v === 'word' || n.v === 'at') res.push(...effectsOf(n.a[1] as Node[]))
  })
  return res
}
