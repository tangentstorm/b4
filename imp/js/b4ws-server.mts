// b4ws: a Jupyter-shaped WebSocket server for b4. See doc/b4ws.org.

import { parseArgs } from 'util'
import { WebSocketServer, type WebSocket } from 'ws'
import { B4VM } from './b4.mjs'
import type { B4Snapshot } from './b4-trace.mjs'

export const DEFAULT_HOST = '127.0.0.1'
export const DEFAULT_PORT = 4447
/** A request that runs more vm steps than this is stopped: the server can do nothing else while code runs. */
export const MAX_STEPS = 20_000_000
/** The longest that one request may sleep, in milliseconds. The Minavo client waits 65 s for an answer. */
export const MAX_SLEEP_MS = 30_000
const MAX_MESSAGE_BYTES = 1 << 20

type Json = Record<string, any>
type Send = (frame: string) => void
export interface KernelLimits { maxSteps?: number, maxSleepMs?: number }
interface Outcome { out: string, error: string | null }

const isObject = (x: unknown): x is Json => typeof x === 'object' && x !== null && !Array.isArray(x)

/** The vm and the snapshots of one connection. It has no native io: code from a web page gets no shell and no files. */
export class B4Kernel {
  private vm = new B4VM()
  private count = 0
  private frames = 0
  private snaps = new Map<number, B4Snapshot>()
  private lastSnap = 0
  private readonly maxSteps: number
  private readonly maxSleepMs: number

  constructor(private readonly send: Send, limits: KernelLimits = {}) {
    this.maxSteps = limits.maxSteps ?? MAX_STEPS
    this.maxSleepMs = limits.maxSleepMs ?? MAX_SLEEP_MS
  }

  /** Answer one message. This is synchronous, so requests run one at a time and in order. */
  handle(text: string): void {
    // For example, JSON.stringify fails on a very deep header. One message must not end the server.
    try { this.answer(text) }
    catch (e: any) { console.error(`b4ws: could not answer a message: ${e?.message ?? e}`) }
  }

  private answer(text: string): void {
    let msg: unknown
    try { msg = JSON.parse(text) }
    catch { console.error('b4ws: ignored a message that is not JSON'); return }
    if (!isObject(msg) || !isObject(msg.header)) { console.error('b4ws: ignored a message with no header'); return }
    const parent = msg.header, content = isObject(msg.content) ? msg.content : {}
    const say = (type: string, body: Json): void => this.say(parent, type, body)
    switch (parent.msg_type) {
    case 'kernel_info_request':
      say('kernel_info_reply', { status: 'ok', implementation: 'b4ws' })
      break
    case 'execute_request':
      this.execute(say, content.code)
      break
    case 'reset_request':
      this.vm = new B4VM()
      say('reset_reply', { status: 'ok' })
      break
    case 'snapshot_request':
      this.snaps.set(++this.lastSnap, this.vm.snapshot())
      say('snapshot_reply', { status: 'ok', snapshot: this.lastSnap })
      break
    case 'restore_request': {
      const snap = this.snaps.get(content.snapshot)
      if (snap) this.vm = B4VM.fromSnapshot(snap)
      say('restore_reply', snap ? { status: 'ok' }
        : { status: 'error', ename: 'B4Error', evalue: `unknown snapshot: ${JSON.stringify(content.snapshot)}` })
    } break
    case 'drop_request':
      if (Array.isArray(content.snapshots)) for (const id of content.snapshots) this.snaps.delete(id)
      say('drop_reply', { status: 'ok' })
      break
    default:
      console.error(`b4ws: ignored msg_type ${JSON.stringify(parent.msg_type)}`)
    }
  }

  private say(parent: Json, msg_type: string, content: Json): void {
    const header = { msg_id: `b4ws-${++this.frames}`, msg_type, session: parent.session ?? 'b4ws' }
    this.send(JSON.stringify({ header, parent_header: parent, metadata: {}, content }))
  }

  private execute(say: (type: string, body: Json) => void, code: unknown): void {
    const execution_count = ++this.count
    say('status', { execution_state: 'busy' })
    const { out, error } = typeof code === 'string' ? this.run(code)
      : { out: '', error: 'content.code must be a string' }
    if (error === null) {
      say('execute_result', { execution_count, data: { 'text/plain': out } })
      say('execute_reply', { status: 'ok', execution_count })
    } else {
      if (out) say('stream', { name: 'stdout', text: out + '\n' })
      say('error', { ename: 'B4Error', evalue: error, traceback: [error] })
      say('execute_reply', { status: 'error', execution_count })
    }
    say('status', { execution_state: 'idle' })
  }

  /** Run lines until one fails. A request that is stopped at a limit leaves the vm as it was before. */
  private run(code: string): Outcome {
    const vm = this.vm, before = vm.snapshot(), { step, io } = vm
    const out: string[] = [], errors: string[] = []
    let steps = this.maxSteps, sleep = this.maxSleepMs, stopped = ''
    // b4i catches what an immediate op throws and goes on, so `stopped` is the record, not the exception.
    const stop = (why: string): never => { stopped ||= `stopped: ${why}`; throw new Error(stopped) }
    vm.out = msg => { out.push(msg) }
    vm.onError = msg => { if (msg !== stopped) errors.push(msg) }
    vm.onTerm = ch => { vm.ob.push(ch) } // the same buffer as `io` emit, so the order stays
    vm.step = () => {
      if (stopped || steps-- <= 0) stop(`the code ran more than ${this.maxSteps} steps`)
      step.call(vm)
    }
    vm.io = () => {
      if (String.fromCharCode(vm.ds.at(-1)!) === 'S') {
        const ms = Math.max(0, vm.ds.at(-2) || 0)
        if (ms > sleep) stop(`the code slept more than ${this.maxSleepMs} ms`)
        sleep -= ms
      }
      io.call(vm)
    }
    try {
      for (const line of code.split(/\r\n|\r|\n/)) {
        vm.b4i(line)
        if (errors.length || stopped) break
      }
    } catch (e: any) {
      if (!stopped) errors.push(String(e?.message ?? e))
      if (vm.ob.length) { out.push(vm.ob.join('')); vm.ob = [] } // else the next request prints it
    }
    if (stopped) { errors.push(stopped); this.vm = B4VM.fromSnapshot(before) }
    else { delete (vm as any).step; delete (vm as any).io; vm.onError = null }
    return { out: out.join('\n'), error: errors.length ? errors.join('\n') : null }
  }
}

export interface ServeOptions extends KernelLimits { host?: string, port?: number }

/** Start the server. The promise ends when it listens, or fails when it cannot. */
export function serve({ host = DEFAULT_HOST, port = DEFAULT_PORT, ...limits }: ServeOptions = {}): Promise<WebSocketServer> {
  return new Promise((ok, no) => {
    const wss = new WebSocketServer({ host, port, maxPayload: MAX_MESSAGE_BYTES })
    wss.once('error', no)
    wss.once('listening', () => { wss.off('error', no); ok(wss) })
    wss.on('connection', (ws: WebSocket) => {
      const kernel = new B4Kernel(frame => ws.send(frame), limits)
      ws.on('message', data => kernel.handle(data.toString()))
      ws.on('error', e => console.error(`b4ws: ${e.message}`)) // a bad frame must not end the server
    })
  })
}

export const USAGE = `usage: b4ws [--host HOST] [--port PORT]
  --host HOST   the address to listen on (B4WS_HOST, default ${DEFAULT_HOST})
  --port PORT   the port to listen on (B4WS_PORT, default ${DEFAULT_PORT})
  --help        show this text`

/** Read the flags, then the environment, then the defaults. An empty variable counts as not set. */
export function readOptions(args: string[], env: Record<string, string | undefined>): { host: string, port: number, help: boolean } {
  const { values } = parseArgs({ args, options: {
    host: { type: 'string' }, port: { type: 'string' }, help: { type: 'boolean', short: 'h' } } })
  const text = values.port ?? (env.B4WS_PORT || String(DEFAULT_PORT)), port = Number(text)
  if (!/^\d+$/.test(text) || port > 65535) throw new Error(`not a port number: ${text}`)
  const host = values.host ?? (env.B4WS_HOST || DEFAULT_HOST)
  if (!host) throw new Error('the host is empty') // Node would listen on every address
  return { host, port, help: values.help ?? false }
}
