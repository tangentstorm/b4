import { test } from 'node:test'
import assert from 'node:assert/strict'
import { spawn } from 'node:child_process'
import { once } from 'node:events'
import { WebSocket } from 'ws'
import { B4Kernel, serve, readOptions } from '../dist/b4ws-server.mjs'

const request = (msg_type, content = {}, msg_id = 'm1') =>
  ({ header: { msg_id, msg_type, session: 's1' }, parent_header: {}, metadata: {}, content })

// a kernel with no socket
function setup(limits) {
  const frames = [], k = new B4Kernel(f => frames.push(JSON.parse(f)), limits)
  const raw = text => { frames.length = 0; k.handle(text); return [...frames] }
  const ask = (type, content) => raw(JSON.stringify(request(type, content)))
  const run = code => ask('execute_request', { code })
  const text = code => run(code).find(f => f.header.msg_type === 'execute_result')?.content.data['text/plain']
  const error = code => run(code).find(f => f.header.msg_type === 'error')?.content.evalue
  return { raw, ask, run, text, error }}

const brief = frames => frames.map(f => [f.header.msg_type, f.content])

// run f while console.error and console.log are silent
async function quiet(f) {
  const { error, log } = console
  console.error = console.log = () => {}
  try { return await f() } finally { Object.assign(console, { error, log }) }}

test('kernel_info_request gets a kernel_info_reply', () => {
  const { ask } = setup()
  assert.deepEqual(brief(ask('kernel_info_request')), [['kernel_info_reply', { status: 'ok', implementation: 'b4ws' }]])})

test('each frame has the full envelope and names its request', () => {
  const { run } = setup(), frames = run('1')
  for (const f of frames) {
    assert.deepEqual(Object.keys(f), ['header', 'parent_header', 'metadata', 'content'])
    assert.deepEqual(f.parent_header, { msg_id: 'm1', msg_type: 'execute_request', session: 's1' })
    assert.equal(f.header.session, 's1')}
  assert.equal(new Set(frames.map(f => f.header.msg_id)).size, frames.length)})

test('code that works: busy, execute_result, execute_reply, idle', () => {
  const { run } = setup()
  assert.deepEqual(brief(run('2 3 ad ?d')), [
    ['status', { execution_state: 'busy' }],
    ['execute_result', { execution_count: 1, data: { 'text/plain': 'ds: [5]' } }],
    ['execute_reply', { status: 'ok', execution_count: 1 }],
    ['status', { execution_state: 'idle' }]])
  assert.deepEqual(brief(run('zp'))[1], ['execute_result', { execution_count: 2, data: { 'text/plain': '' } }])})

test('code that fails: busy, error, execute_reply, idle', () => {
  const { run, text } = setup()
  assert.deepEqual(brief(run('7 nope')), [
    ['status', { execution_state: 'busy' }],
    ['error', { ename: 'B4Error', evalue: 'unknown token: nope', traceback: ['unknown token: nope'] }],
    ['execute_reply', { status: 'error', execution_count: 1 }],
    ['status', { execution_state: 'idle' }]])
  assert.equal(text('?d'), 'ds: [7]')})

test('both kinds of failure are errors: printed and thrown', () => {
  const { error } = setup()
  for (const [code, want] of [
    ['nope', 'unknown token: nope'], ['@nope', 'unknown label: @nope'], [':!nope', 'unknown label: nope'],
    ['?nope', '?.no: ?nope'], ['$nope', '$.no: $nope'], ['.i', 'not in asm mode: .i'],
    ['/nope', "invalid address for '/': /nope"], [': .nope', '.no: .nope'],
    ['nope nada', 'unknown token: nope\nunknown token: nada']]) assert.equal(error(code), want, code)})

test('a program that prints the text of an error does not fail', () => {
  const { text } = setup(), msg = 'unknown token: x'
  const emit = [...msg].map(c => `${c.charCodeAt(0).toString(16).toUpperCase()} 65 io`).join(' ')
  assert.equal(text(emit), msg)})

// run f, and give what it wrote to the console of the server
function consoleOf(f) {
  const seen = [], was = {}
  for (const k of ['log', 'info', 'warn', 'error']) { was[k] = console[k]; console[k] = (...a) => seen.push(a) }
  try { f() } finally { Object.assign(console, was) }
  return seen}

test('terminal output goes to the client: immediate, compiled, mixed with io, and before a failure', () => {
  const { run, text } = setup()
  assert.deepEqual(consoleOf(() => {
    assert.equal(text("'z 'e tm"), 'z')
    assert.equal(text(":hi lb 'h lb 'e tm lb 'i lb 'e tm rt\nhi\nhi"), 'hi\nhi')
    assert.equal(text("'a 'e io 'b 'e tm 'c 'e io"), 'abc')
    assert.deepEqual(brief(run("'q 'e tm nope"))[1], ['stream', { name: 'stdout', text: 'q\n' }])
    assert.deepEqual(brief(run("'r 'e tm /nope"))[1], ['stream', { name: 'stdout', text: 'r\n' }])
    assert.equal(text(''), '')
  }), [])})

test('problems that b4i writes to the console are errors for the client', () => {
  const { error } = setup({ maxSleepMs: 1 })
  assert.deepEqual(consoleOf(() => {
    assert.equal(error(':x 00\n1 +x'), 'TODO: +label: +x')
    assert.equal(error(`:200 c0 .i ${'c0 '.repeat(130)}.t`), 'hop too far! dist: 132')
    assert.equal(error('300 :200 .t'), 'invalid forward hop')
    assert.equal(error("7FFFFFFF 'S io"), 'stopped: the code slept more than 1 ms')
  }), [])})

test('output before a failure is a stream, and does not leak into the next request', () => {
  const { run, text } = setup()
  assert.deepEqual(brief(run('?d nope')).slice(1, 3), [
    ['stream', { name: 'stdout', text: 'ds: []\n' }],
    ['error', { ename: 'B4Error', evalue: 'unknown token: nope', traceback: ['unknown token: nope'] }]])
  assert.deepEqual(brief(run("'A 'e io /nope"))[1], ['stream', { name: 'stdout', text: 'A\n' }])
  assert.equal(text(''), '')})

test('code with many lines runs line by line and stops at the first failure', () => {
  const { text, error } = setup()
  assert.equal(text(':double du ad rt # a comment\r\n4 double\n?d\n?d'), 'ds: [8]\nds: [8]')
  assert.equal(error('1\nnope\n2'), 'unknown token: nope')
  assert.equal(text('?d'), 'ds: [8 1]')})

test('a loop without an end is stopped, and the vm goes back to its state before', () => {
  const { error, text } = setup({ maxSteps: 1000 })
  text(':loop hp 00\n5')
  assert.equal(error('6 loop'), 'stopped: the code ran more than 1000 steps')
  assert.equal(text('?d ?c'), 'ds: [5]\ncs: []')
  assert.equal(text(':three c1 c2 ad rt\nthree ?d'), 'ds: [5 3]')})

test('a sleep that is too long is stopped, in immediate mode and in compiled code', () => quiet(() => {
  const { error, text } = setup({ maxSleepMs: 20 }), why = 'stopped: the code slept more than 20 ms'
  text(":nap lb 'S io rt\n5")
  assert.equal(error("7FFFFFFF 'S io 6"), why)
  assert.equal(error('7FFFFFFF nap'), why)
  assert.equal(error('F nap F nap'), why)
  assert.equal(text('1 nap ?d'), 'ds: [5]')}))

test('the vm has no native io and /q does not end the kernel', () => {
  const { text } = setup()
  assert.equal(text("100 'p io ?d"), 'ds: [100]')
  assert.equal(text('/q'), '')
  assert.equal(text('?d'), 'ds: [100]')})

test('snapshot, restore, reset, and drop', () => {
  const { ask, text, error } = setup(), one = (...a) => brief(ask(...a))[0]
  text(':five 5 rt\n1')
  assert.deepEqual(one('snapshot_request'), ['snapshot_reply', { status: 'ok', snapshot: 1 }])
  text('2')
  assert.deepEqual(one('snapshot_request'), ['snapshot_reply', { status: 'ok', snapshot: 2 }])
  assert.deepEqual(one('restore_request', { snapshot: 1 }), ['restore_reply', { status: 'ok' }])
  assert.equal(text('?d'), 'ds: [1]')
  text(':100 01 02\n9')
  one('restore_request', { snapshot: 1 }) // the work after a restore did not change the snapshot
  assert.equal(text('?d'), 'ds: [1]')
  one('reset_request')
  assert.equal(text('?d'), 'ds: []')
  assert.equal(error('five'), 'unknown token: five')
  one('restore_request', { snapshot: 2 })
  assert.equal(text('?d'), 'ds: [1 2]')
  assert.deepEqual(one('drop_request', { snapshots: [2] }), ['drop_reply', { status: 'ok' }])
  assert.deepEqual(one('restore_request', { snapshot: 2 }),
    ['restore_reply', { status: 'error', ename: 'B4Error', evalue: 'unknown snapshot: 2' }])
  assert.equal(text('?d'), 'ds: [1 2]')})

test('bad messages do not end the kernel', () => quiet(() => {
  const { raw, ask, text } = setup()
  for (const m of ['{', 'null', '[]', '3', '{}', '{"header":null}', '{"header":{"msg_type":"what"}}'])
    assert.deepEqual(raw(m), [], m)
  const deep = '['.repeat(200_000) + ']'.repeat(200_000)
  assert.deepEqual(raw(`{"header":{"msg_type":"kernel_info_request","x":${deep}}}`), [])
  assert.equal(ask('restore_request', { snapshot: { toString: 1 } })[0].content.status, 'error')
  assert.equal(ask('execute_request', {})[1].content.evalue, 'content.code must be a string')
  assert.equal(ask('execute_request', null)[1].content.evalue, 'content.code must be a string')
  assert.equal(text('1 ?d'), 'ds: [1]')}))

test('options: flags, then the environment, then the defaults', () => {
  const at = (args, env = {}) => { const { host, port } = readOptions(args, env); return `${host}:${port}` }
  assert.equal(at([]), '127.0.0.1:4447')
  assert.equal(at([], { B4WS_HOST: '', B4WS_PORT: '' }), '127.0.0.1:4447')
  assert.equal(at([], { B4WS_HOST: '::1', B4WS_PORT: '5000' }), '::1:5000')
  assert.equal(at(['--host', 'localhost', '--port=6000'], { B4WS_HOST: '::1', B4WS_PORT: '5000' }), 'localhost:6000')
  for (const p of ['x', '', '65536', '1.5', '0x10']) assert.throws(() => at([`--port=${p}`]), /not a port number/, p)
  assert.throws(() => at(['--host=']), /host is empty/)
  assert.throws(() => at(['--nope']))})

// -- the socket, on the loopback address only ------------------------------

async function client(port) {
  const ws = new WebSocket(`ws://127.0.0.1:${port}`), frames = []
  let wake = () => {}
  ws.on('message', d => { frames.push(JSON.parse(d.toString())); wake() })
  await once(ws, 'open')
  const run = async (code, msg_id) => {
    ws.send(JSON.stringify(request('execute_request', { code }, msg_id)))
    const mine = () => frames.filter(f => f.parent_header.msg_id === msg_id)
    while (mine().at(-1)?.content.execution_state !== 'idle') await new Promise(ok => { wake = ok })
    return mine().find(f => f.header.msg_type === 'execute_result').content.data['text/plain']}
  return { ws, run }}

test('each connection has its own vm, and a bad frame ends only its own connection', () => quiet(async () => {
  const wss = await serve({ port: 0 })
  try {
    const { address, port } = wss.address()
    assert.equal(address, '127.0.0.1')
    const a = await client(port), b = await client(port)
    await a.run('1 2', 'a1')
    assert.equal(await b.run('?d', 'b1'), 'ds: []')
    assert.equal(await a.run('?d', 'a2'), 'ds: [1 2]')
    b.ws.send('x'.repeat((1 << 20) + 1))
    const [code] = await once(b.ws, 'close')
    assert.equal(code, 1009)
    assert.equal(await a.run('?d', 'a3'), 'ds: [1 2]')
    await assert.rejects(serve({ port }), { code: 'EADDRINUSE' })
  } finally {
    for (const c of wss.clients) c.terminate()
    await new Promise(ok => wss.close(ok))
  }}))

test('the b4ws program: it says where it listens, and fails when the port is in use', { timeout: 20_000 }, async () => {
  const start = (port) => spawn(process.execPath, [new URL('../dist/b4ws.mjs', import.meta.url).pathname],
    { env: { ...process.env, B4WS_HOST: '', B4WS_PORT: String(port) } })
  const p = start(0)
  try {
    const [line] = await once(p.stdout, 'data')
    const port = /^b4ws listening on ws:\/\/127\.0\.0\.1:(\d+)\n$/.exec(line.toString())?.[1]
    assert.ok(port, line.toString())
    const c = await client(port)
    assert.equal(await c.run('2 3 ad ?d', 'c1'), 'ds: [5]')
    c.ws.terminate()
    const q = start(port)
    assert.deepEqual(await once(q, 'exit'), [1, null])
  } finally { p.kill() }})
