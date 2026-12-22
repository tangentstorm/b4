import { test } from 'node:test'
import assert from 'node:assert/strict'
import { B4VM } from '../dist/b4.mjs'
import { addNativeIo } from '../dist/b4-native.mjs'
import { B4Recorder } from '../dist/b4-recorder.mjs'
import { formatTrace, parseTrace, encodeTrace, decodeTrace, node, forward, backward, inverse,
         cloneState } from '../dist/b4-trace.mjs'

// a vm that keeps its output, with a recorder
function setup(opts) {
  const vm = new B4VM(), out = []
  vm.out = s => out.push(s)
  const start = o => new B4Recorder(vm, o ?? opts)
  return { vm, out, start, run: (...ls) => ls.forEach(l => vm.b4i(l)) }}

// the text of the last world and its net
const last = rec => formatTrace(rec.nodes().filter(n => n.v !== 'keyframe').slice(-2))

// each log must survive both forms, and each net must roll both ways
function check(rec) {
  const ns = rec.nodes(), text = rec.text()
  assert.deepEqual(parseTrace(text), ns)
  assert.deepEqual(decodeTrace(encodeTrace(ns)), ns)
  assert.equal(formatTrace(decodeTrace(rec.bytes())), text)
  for (let i = 1; i <= rec.worlds.length; i++) {
    const a = rec.stateAt(i-1), b = rec.stateAt(i), { net, node: w } = rec.worlds[i-1]
    const f = cloneState(a); forward(f, net); assert.deepEqual(f, b)
    const r = cloneState(b); backward(r, net); assert.deepEqual(r, a)
    // the entries of the words add up to the same full state
    const s = cloneState(a); forward(s, [w]); assert.deepEqual(s, b, `world ${i}`)
    backward(s, [w]); assert.deepEqual(s, a, `world ${i} back`)
  }}

test('interactive words: the example from the issue', () => {
  const { start, run } = setup(), rec = start()
  run('2 3 ad')
  assert.equal(last(rec), `world 1 in "2 3 ad" [
  word "2"  ds push [2]
  word "3"  ds push [3]
  word "ad"  ds pop [2 3]  ds push [5]
] out ""
net 1 [ ds was [] now [5] ]
`)
  check(rec)})

test('a command by name: the example from the issue', () => {
  const { start, run } = setup()
  run(':140 :double du ad rt', '2')
  const rec = start()
  run('double')
  assert.equal(last(rec), `world 1 in "double" [
  word "double" [
    at 140  ds pop [2]  ds push [2 2]
    at 141  ds pop [2 2]  ds push [4]
    at 142  ret
  ]
] out ""
net 1 [ ds was [2] now [4] ]
`)
  check(rec)})

test('^R runs a command, and nested calls have call and ret', () => {
  const { start, run } = setup()
  run(':140 :one c1 rt', ':150 :D one rt', ':160 :E ^D rt')
  const rec = start()
  run('^E')
  assert.match(last(rec), /word "\^E" \[\n    at 160  cs push \[161\]  call\n    at 150  cs push \[155\]  call\n    at 140  ds push \[1\]\n    at 141  cs pop \[155\]  ret\n    at 155  cs pop \[161\]  ret\n    at 161  ret\n  \]/)
  check(rec)})

test('assembly: memory, labels, and forward references are recorded', () => {
  const { start, run } = setup(), rec = start()
  run(':100 AA')
  assert.match(last(rec), /word "AA"  set 7C from 0 to 1  set 100 from 0 to AA/)
  run(':w jm >later', ':later "hi"', '/p', '/C', ':later c1', ':w')
  check(rec)
  rec.jump(4)
  assert.deepEqual(Object.keys(rec.stateAt(4).labels), ['w', 'later'])
  rec.jump(5)
  assert.deepEqual(rec.stateAt(5).labels, {})})

test('the debugger: /s, a break, and /g', () => {
  const { vm, start, run } = setup()
  run(':140 :f c1 db c2 rt', ':100 c4 hl')
  const rec = start()
  run('/s')
  assert.match(last(rec), /word "\/s" \[\n    at 100  ds push \[4\]\n    end  ip from 100 to 101\n  \]/)
  run('f')
  // the run is not done, so its frame is on the control stack
  assert.match(last(rec), /cs push \[101 0\]\n    at 140/)
  assert.deepEqual(vm.cs, [0x101, 0])
  run('/g')
  assert.match(last(rec), /at 142  ds push \[2\]\n    at 143  cs pop \[0\]  ret/)
  check(rec)})

test('hl leaves the frame on the stack, and the log says so', () => {
  const { start, run } = setup()
  run(':140 :f hl')
  const rec = start()
  run('f')
  check(rec)})

test('a step by the host is a world too, and it can be replayed', () => {
  const { vm, start, run } = setup()
  run(':100 c1 c2 hl')
  const rec = start()
  vm.step(); vm.step()
  assert.equal(rec.worlds.length, 2)
  assert.match(last(rec), /world 2 in "" \[\n  word "\/s" \[\n    at 101  ds push \[2\]/)
  run('ad')
  assert.deepEqual(rec.edit(3, 'sb'), { ok: true })
  assert.deepEqual(vm.ds, [-1])
  assert.deepEqual(rec.edit(1, '7'), { ok: true })
  assert.deepEqual(vm.ds, [6]) // 7, then the step at 100 pushes 1
  check(rec)})

test('ticks off: words and net only, and effects stay', () => {
  const { start, run } = setup()
  run(":140 :f du lb 'e io ad rt")
  const rec = start({ ticks: false })
  run('41 42 f')
  assert.doesNotMatch(rec.text(), /\bat\b/)
  assert.match(last(rec), /once emit "B"/)
  check(rec)})

test('loops and memory ops roll both ways', () => {
  const { start, run } = setup()
  run(':140 :f lb 3 dc :150 c1 +X lb 80 wb c1 lb 80 wi nx F5 rt', ':140 lb 3 dc jm $150')
  const rec = start()
  run('9 f', '5 !A 5 !A', '7 +A', '0 0 ad 5 5 xr', '1 2 sw ov zp nt')
  check(rec)})

test('odd values survive both forms', () => {
  const l = [0, -1, 0x7fffffff, -(2**31), 2**40, 2**60, -(2**80), NaN, Infinity, -Infinity, -0,
             undefined, 0.5, -1.25, 2**49, 2**50, 'a "b" [ ] \n\\ \ud800 \u2028']
  const ns = [node('ds push', l), node('op', 'x "y"', []), node('op', '', []), node('op', '\u03bb', ['\x7f\xe9']), node('label', '#a', undefined, 1),
              node('gives', [node('gives', [])]), node('world', 1, 'q"\\', [], 'a\nb'),
              node('keyframe', 0x1234, Uint8Array.from([0, 1, 255]))]
  assert.deepEqual(parseTrace(formatTrace(ns)), ns)
  assert.deepEqual(decodeTrace(encodeTrace(ns)), ns)
  assert.match(formatTrace(ns), /^[\n -~]*$/) // ASCII only
  assert.match(formatTrace(ns), /keyframe after 1234 #\{0001FF\}/)
  assert.deepEqual(inverse(inverse(ns.slice(0, 1))), ns.slice(0, 1))})

test('a stack underflow is recorded and rolls back', () => {
  const { start, run } = setup(), rec = start()
  run('ad', '1 0 dv', 'zp zp zp du')
  check(rec)
  rec.jump(0)
  // a write to no address must not leave anything behind in the vm
  const b = setup(), rb = b.start()
  b.run('FF cd wb', 'FF cd wi')
  assert.deepEqual(Object.keys(b.vm.ram).filter(k => !/^\d+$/.test(k)), [])
  check(rb)})

test('a bad trace is refused', () => {
  const { start, run, vm } = setup(), rec = start()
  run('1', '2')
  const b = rec.bytes(), text = rec.text()
  for (let i = 1; i < b.length; i += 7) {
    const v2 = new B4VM()
    // a cut between two entries can be a full log
    try { B4Recorder.load(v2, b.slice(0, i)) } catch { assert.equal(v2.rec, null) }
  }
  for (const s of ['bogus 1', 'set 1 from 2', 'world 1 in "a" [', 'ds push [zz]', 'ds push 1', 'emit x', '"'])
    assert.throws(() => parseTrace(s), /bad trace/, s)
  assert.throws(() => decodeTrace(Uint8Array.from([1, 2, 3, 4])), /bad trace/)
  assert.throws(() => B4Recorder.load(new B4VM(), text.replace('world 2', 'world 3')), /out of place/)
  assert.throws(() => B4Recorder.load(vm, text), /already has a recorder/)
  assert.deepEqual(vm.ds, [1, 2])})

test('jump goes to any world, prints nothing, and runs nothing', () => {
  const { vm, out, start, run } = setup({ keyEvery: 3 }), rec = start()
  for (let i = 1; i <= 10; i++) run(`${i.toString(16).toUpperCase()} !A @A 'x 'e io`)
  assert.equal(rec.text().match(/^keyframe/gm).length, 4)
  assert.equal(out.length, 10)
  for (const n of [3, 10, 0, 7, 6, 1]) {
    rec.jump(n)
    assert.equal(vm._gr('A'), n)
    assert.equal(vm.ds.length, n)
  }
  assert.equal(out.length, 10)
  assert.throws(() => rec.jump(11), /no world/)
  assert.throws(() => rec.jump(-1), /no world/)
  check(rec)})

test('jump drops a change that the host made after the last world', () => {
  const { vm, start, run } = setup(), rec = start()
  run('1', '2')
  vm.ram[0x200] = 9; vm.ds.push(5)
  rec.jump(1); rec.jump(2)
  assert.deepEqual(vm.ds, [1, 2])
  assert.equal(vm.ram[0x200], 0)})

test('a new line in an earlier world drops the later worlds and keyframes', () => {
  const { vm, start, run } = setup({ keyEvery: 1 }), rec = start()
  run('1', '2', '3')
  rec.jump(1)
  run('9')
  assert.deepEqual(vm.ds, [1, 9])
  assert.equal(rec.worlds.length, 2)
  assert.deepEqual(rec.stateAt(2).ds, [1, 9])
  check(rec)})

test('a change by the host is part of the next world, and edit keeps it', () => {
  const { vm, start, run } = setup(), rec = start()
  run('1')
  vm.ram[0x200] = 0x77
  vm.ob.push('q')
  run('200 rb')
  assert.match(last(rec), /  host \[ set 200 from 0 to 77  ob push \["q"\] \]\n/)
  assert.deepEqual(rec.edit(1, '5'), { ok: true })
  assert.deepEqual(vm.ds, [5, 0x77])
  check(rec)})

test('edit runs the later lines again, and prints nothing', () => {
  const { vm, out, start, run } = setup(), rec = start()
  run(':140 :sq du ml rt', '3', 'sq', '?d')
  out.length = 0
  assert.deepEqual(rec.edit(2, '4'), { ok: true })
  assert.deepEqual(vm.ds, [16])
  assert.equal(rec.worlds[3].node.a[3], 'ds: [10]')
  assert.deepEqual(out, [])
  run('?d')
  assert.deepEqual(out, ['ds: [10]'])
  assert.throws(() => rec.edit(0, '1'), /no world/)
  assert.throws(() => rec.edit(6, '1'), /no world/)
  check(rec)})

// q: ( prompt -- n ) gives the next answer. The handler counts its calls.
function asker(vm, answers) {
  let calls = 0
  vm.addIo('q', vm => { calls++; vm.dpop(); vm.dput(answers.shift()) })
  return () => calls}

test('edit replays recorded input in order, and does not call the host', () => {
  const { vm, start, run } = setup(), calls = asker(vm, [0x11, 0x22])
  const rec = start()
  run('5', "7 'q io", "8 'q io")
  assert.match(last(rec), /once op io\.q \[8\]  gives \[ ds push \[22\] \]/)
  assert.deepEqual(rec.edit(1, '6'), { ok: true })
  assert.deepEqual(vm.ds, [6, 0x11, 0x22])
  assert.equal(calls(), 2)
  // the new worlds hold the input too
  assert.deepEqual(rec.edit(1, '4'), { ok: true })
  assert.deepEqual(vm.ds, [4, 0x11, 0x22])
  check(rec)})

test('edit stops at the first thing that was not recorded', () => {
  const { vm, start, run } = setup(), calls = asker(vm, [0x11, 0x22])
  const rec = start()
  run('7', "du 'q io", '1', "9 'q io")
  const r = rec.edit(1, '6')
  assert.equal(r.ok, false)
  assert.equal(r.world, 2)
  assert.match(r.reason, /does not match/)
  assert.deepEqual(r.rest, ["du 'q io", '1', "9 'q io"])
  // the vm is at the last good world, and it still works
  assert.equal(rec.pos, 1)
  assert.deepEqual(vm.ds, [6])
  assert.equal(calls(), 2)
  run('1 ad')
  assert.deepEqual(vm.ds, [7])
  check(rec)
  // more requests than recorded input, inside a command too
  const b = setup(); asker(b.vm, [1])
  b.run(":140 :ask lb 'q io rt")
  const rb = b.start()
  b.run('3', 'ask')
  assert.match(rb.edit(1, '3 3 ask').reason ?? '', /no more recorded input/)
  assert.deepEqual(b.vm.ds, [3, 1]) // the first ask got the input, the next line did not run
  assert.equal(rb.pos, 1)})

test('a custom op is an effect, at the prompt and in a command', () => {
  const { vm, start, run } = setup()
  let n = 0
  vm.addOp(0xA0, 'zz', () => { n++; vm.dput(vm.dpop() + 100); vm.ram[0x200] = 7 })
  run(':140 :f zz rt')
  const rec = start()
  run('0', '1 zz', '2 f')
  assert.match(last(rec), /at 140  once op zz \[2\]  gives \[ ds push \[66\] \]/)
  assert.deepEqual(rec.edit(1, '5'), { ok: true })
  assert.deepEqual(vm.ds, [5, 101, 102])
  assert.equal(vm.ram[0x200], 7)
  assert.equal(n, 2)
  check(rec)})

test('sleep, tm, and the clear hook do not run again', () => {
  const { vm, start, run } = setup()
  let clears = 0
  vm.onClear = () => { clears++ }
  const rec = start()
  run('1', "14 'S io", '/C', '/q')
  assert.match(rec.text(), /once op io\.S \[14\]/)
  assert.match(rec.text(), /once op \/C \[\]/)
  let byes = 0
  vm.onBye = () => { byes++ }
  run('/q')
  assert.match(last(rec), /once op \/q \[\]/)
  const t0 = Date.now(), log = console.log, logged = []
  console.log = s => logged.push(s)
  try {
    run("'z 'e tm")
    assert.deepEqual(rec.edit(1, '2'), { ok: true })
  } finally { console.log = log }
  assert.ok(Date.now() - t0 < 20, 'slept again')
  assert.deepEqual(logged, ['z'])
  assert.equal(clears, 1)
  assert.equal(byes, 1)})

test('a handler that writes the same bytes again still replays all of them', () => {
  const { vm, start, run } = setup()
  vm.addIo('t', vm => { vm.noteRead('ab'); vm._writeStr(vm.dpop(), 'ab') })
  run(':200 "ab"')
  const rec = start()
  run('1', "200 't io")
  assert.match(last(rec), /read "ab"  set 200 from 61 to 61  set 201 from 62 to 62/)
  assert.deepEqual(rec.edit(1, ':200 "zz"'), { ok: true })
  assert.equal(vm._readStr(0x200), 'ab')
  check(rec)})

test('text that a handler gets from memory is part of the request', () => {
  const { vm, start, run } = setup()
  vm.addIo('f', vm => { vm.dput(vm._readStr(vm.dpop()).length) })
  const rec = start()
  run(':200 "abc" 00', "200 'f io")
  assert.deepEqual(rec.edit(1, ':200 "abc" 00 00'), { ok: true })
  const r = rec.edit(1, ':200 "xyz" 00')
  assert.equal(r.world, 2)
  assert.match(r.reason, /memory at 200 .*"abc/)})

// Record a request, then edit world 1. The replay must stop at world 2 when
// `other` changes the request, and it must go on when `same` does not.
function request(name, handler, { first, ask = "'q io", same, other, log, prompt }) {
  test(`request: ${name}`, () => {
    for (const ticks of [true, false]) for (const inCommand of prompt ? [false] : [false, true]) {
      const { vm, start, run } = setup()
      let n = 0
      vm.addIo('q', vm => { n++; handler(vm) })
      run(":300 :go lb 'q io rt")
      const rec = start({ ticks })
      const line = inCommand ? ask.replace("'q io", 'go') : ask
      run(first, line)
      if (log) assert.match(last(rec), log)
      check(rec)
      for (const l of [first, same]) if (l !== undefined) {
        assert.deepEqual(rec.edit(1, l), { ok: true }, l)
        if (log) assert.match(last(rec), log) // the new world has the request too
        check(rec)
      }
      const r = rec.edit(1, other)
      assert.equal(r.ok, false, `${name}: ${other}`)
      assert.equal(r.world, 2)
      assert.equal(n, 1)
      check(rec)
    }})}

request('a string with an end that the handler wrote',
  vm => { vm.ram[0x204] = 0; vm.dput(vm._readStr(0x200).length) },
  { first: ':200 "abcdX"', same: ':200 "abcdX" 11', other: ':200 "wxyzX"', log: /saw 200 "abcd"/ })
request('a string with a middle that the handler wrote',
  vm => { vm._writeStr(0x202, 'Z'); vm.ram[0x203] = 0x21; vm.dput(vm._readStr(0x200).length) },
  { first: ':200 "abcde" 00', same: ':200 "abQQe" 00', other: ':200 "abcdx" 00', log: /saw 200 "ab"  saw 204 "e\\u0000"/ })
request('a string that the handler changed after it read it',
  vm => { vm.dput(vm._readStr(0x200).length); vm._writeStr(0x200, 'zz') },
  { first: ':200 "ab" 00', other: ':200 "zz" 00' })
request('ds underflow', vm => vm.dput(vm.dpop() + 1),
  { first: '', same: ':200 11', other: '5', log: /op io\.q \[\]  gives \[ ds short/ })
request('ds underflow after one cell', vm => { vm.dpop(); vm.dput(vm.dpop() + 1) },
  { first: '7', other: '5 7', log: /op io\.q \[7\]  gives \[ ds short/ })
request('ds peek below the bottom', vm => vm.dput(vm.dnos() === undefined ? 1 : 2),
  { first: '7', other: '5 7' })
request('a peek at ds', vm => { vm.dput(vm.dtos() + 1) }, { first: '7', same: '3 7', other: '8' })
request('cs underflow', vm => vm.dput(vm.cpop() ?? 9), // in a command, cs has the frame
  { first: '', other: '5 dc', log: /gives \[ cs short/, prompt: true })
request('a peek at cs', vm => vm.dput(vm.ctos()), { first: '7 dc', same: '3 dc 7 dc', other: '8 dc', prompt: true })
request('a register', vm => vm.dput(vm._gr('A') + 1),
  { first: '5 !A', same: '5 !A 6 !B', other: '6 !A', log: /saw 4 "\\u0005\\u0000\\u0000\\u0000"/ })
request('one byte, with rb', vm => { vm.dput(0x200); vm.rb() }, { first: ':200 11', same: ':200 11 12', other: ':200 12' })
request('code that the handler runs', vm => vm.imrun(0x200), { first: ':200 c1 rt', other: ':200 c2 rt' })
request('a label that the handler uses', vm => vm.b4i('foo'),
  { first: ':200 c1 rt :210 c2 rt :200 :foo', other: ':200 c1 rt :210 c2 rt :210 :foo', log: /knew \[/ })

test('the native handlers: output once, files not touched on replay', () => {
  const { vm, start, run } = setup()
  addNativeIo(vm)
  const rec = start(), write = process.stdout.write, wrote = []
  run(':200 "/no/such/file" 00', "200 'x io")
  process.stdout.write = s => wrote.push(s)
  try {
    run("'k", "'o io")
    assert.match(last(rec), /ds pop \[6F\]  ds pop \[6B\]  once emit "k"/)
    assert.deepEqual(rec.edit(3, "'m"), { ok: true }) // other output is no discrepancy
  } finally { process.stdout.write = write }
  assert.deepEqual(wrote, ['k'])
  check(rec)})

test('an error is part of the world, and the log goes on', () => {
  const { vm, start, run } = setup(), rec = start()
  assert.throws(() => run('1 >x 2'), /forward ref/)
  assert.match(last(rec), /word ">x"  fail "forward ref/)
  run('3')
  assert.deepEqual(vm.ds, [1, 3])
  assert.deepEqual(rec.edit(2, '4'), { ok: true })
  assert.deepEqual(rec.edit(1, '7 >x'), { ok: true })
  assert.deepEqual(vm.ds, [7, 4])
  check(rec)})

test('a handler that fails halfway fails the same way on replay', () => {
  const { vm, start, run } = setup()
  let n = 0
  vm.addIo('b', vm => { n++; vm.dpop(); vm.dput(0x55); throw new Error('boom') })
  run(":140 :f lb 'b io rt")
  const rec = start()
  run('1')
  assert.throws(() => run('2 f'), /boom/)
  assert.deepEqual(rec.edit(1, '9'), { ok: true })
  assert.deepEqual(vm.ds, [9, 0x55])
  assert.equal(n, 1)
  assert.match(last(rec), /fail "boom"/)
  check(rec)})

test('a handler that uses the vm again is one effect', () => {
  const { vm, out, start, run } = setup()
  let rec, busy = 0
  vm.addIo('n', vm => {
    vm.b4i('1 2 ad ?d')
    for (const f of [() => rec.jump(0), () => rec.edit(1, ''), () => rec.detach()])
      try { f() } catch (e) { if (/busy/.test(e.message)) busy++ }
  })
  rec = start()
  run('8', "'n io", '1')
  assert.equal(busy, 3)
  assert.equal(rec.worlds.length, 3)
  assert.equal(rec.worlds[1].node.a[3], 'ds: [8 3]')
  assert.deepEqual(rec.edit(3, '2'), { ok: true })
  assert.deepEqual(rec.edit(2, "'n io"), { ok: true })
  assert.equal(rec.worlds[1].node.a[3], 'ds: [8 3]')
  assert.equal(out.length, 1)
  check(rec)})

test('the state between lines rolls too: output buffer and :!label', () => {
  const { vm, start, run } = setup()
  vm.b4hMode = true
  const rec = start()
  run(':200 :a 00 :300', "'A 'e io", ':!a 11', ': ; :b')
  assert.deepEqual(vm.ob, ['A'])
  check(rec)
  assert.equal(rec.stateAt(4).labels.b, 0x300)
  rec.jump(3)
  run(': ; :b')
  assert.equal(rec.stateAt(4).labels.b, 0x300)
  rec.jump(1)
  assert.deepEqual(vm.ob, [])})

test('a log can be saved, loaded, and edited', () => {
  const a = setup({ keyEvery: 2 })
  asker(a.vm, [0x33])
  a.run('9')
  const ra = a.start()
  a.run('1', "2 'q io", '4')
  for (const src of [ra.text(), ra.bytes()]) {
    const vm = new B4VM()
    vm.out = () => assert.fail('printed')
    const rec = B4Recorder.load(vm, src)
    assert.deepEqual(vm.snapshot(), a.vm.snapshot())
    assert.equal(rec.text(), ra.text())
    asker(vm, [])
    assert.deepEqual(rec.edit(1, '5'), { ok: true })
    assert.deepEqual(vm.ds, [9, 5, 0x33, 4])
  }})

test('one recorder for one vm, and detach ends the recording', () => {
  const { vm, start, run } = setup(), rec = start()
  assert.throws(() => start(), /already/)
  run('1')
  rec.detach()
  run('2')
  assert.equal(rec.worlds.length, 1)
  assert.throws(() => start({ keyEvery: 0 }), /keyEvery/)
  start()
  assert.ok(vm.rec)})

test('a snapshot from an older version still loads', () => {
  const vm = new B4VM()
  vm.b4i(':140 :f c1 rt')
  const { ram, ds, cs, ip, vw, labels, fwds } = vm.snapshot()
  const v2 = B4VM.fromSnapshot({ ram, ds, cs, ip, vw, labels, fwds })
  v2.b4i('f')
  assert.deepEqual(v2.ds, [1])})

// what a nested line shows
request('?d in a handler', vm => vm.b4i('?d'),
  { first: '1', same: '1 2 zp', other: '2', log: /op io\.q \[1\]  gives \[ ds short/ })
request('?d in a handler, more cells below', vm => vm.b4i('?d'), { first: '1', other: '5 1' })
request('?d in a handler, empty stack', vm => vm.b4i('?d'), { first: '', other: '5' })
request('?c in a handler', vm => vm.b4i('?c'), { first: '1 dc', other: '2 dc', prompt: true })
request('fmtStacks', vm => vm.dput(vm.fmtStacks().ds.length), { first: '1', other: '11 1' })
request('?i in a handler', vm => vm.b4i('?i'), { first: '/200', other: '/201', log: /held ip \[/, prompt: true })
request('/s in a handler', vm => vm.b4i('/s'), { first: ':100 c1 c1', other: ':100 c1 c1 : ; /101', prompt: true })
request('?R in a handler', vm => vm.b4i('?A'), { first: '5 !A', same: '5 !A 6 !B', other: '6 !A' })
request('?100 in a handler', vm => vm.b4i('?200 ?200x'), { first: ':200 11', same: ':200 11 :210 1', other: ':200 12' })
request('/p in a handler', vm => vm.b4i('/p'), { first: ':a', other: ':b' })
request('/f in a handler', vm => vm.b4i('/f'), { first: ': >a', other: ': >b' })
request('labelHere in a handler', vm => { vm.labelHere('a') }, { first: '', other: ': >a' })
request('; in a handler', vm => vm.b4i(': ;'), { first: ':a :!a', other: ':a : 01 :!a', prompt: true })
request('/R in a handler', vm => vm.b4i('/R'), { first: '1', other: '5 1', prompt: true })
request('a direct read of ip', vm => vm.dput(vm.ip), { first: '/200', other: '/201', prompt: true })
request('a direct read of dbg', vm => vm.dput(vm.dbg), { first: '', other: 'db', prompt: true })
request('a direct read of st', vm => vm.dput(vm.st), { first: '', other: ':100 db : ; /100 /g /100', prompt: true })
request('snapshot in a handler', vm => vm.dput(vm.snapshot().ram[0x200]), { first: ':200 11', other: ':200 12' })

test('request: output that waits when a handler runs a line', () => {
  for (const [first, same, other] of [["'a 'e io 'q io", "'a 'e io 'q io 1", "'b 'e io 'q io"]])
    for (const inner of ['1', '/ox?']) {
      const { vm, start, run } = setup()
      vm.addIo('q', vm => vm.b4i(inner))
      const rec = start()
      run(first)
      assert.match(last(rec), /held ob \["a"\]/)
      check(rec)
      assert.deepEqual(rec.edit(1, same), { ok: true })
      check(rec)
      assert.equal(rec.edit(1, other).ok, false)
    }})

// Each way to set a scalar must set it on replay too, even when the value was
// the same in the recording. The edited line leaves st = 1 and dbg = 1.
for (const [name, f, want] of [
  ['rt in a step', vm => { vm.ip = 0x100; vm.cput(0); vm.step() }, { st: 0 }],
  ['hl in a step', vm => { vm.ip = 0x108; vm.step() }, { st: 0 }],
  ['db in a step', vm => { vm.ip = 0x110; vm.step() }, { dbg: 1 }],
  ['rt', vm => { vm.cput(0); vm.rt() }, { st: 0 }],
  ['hl', vm => vm.hl(), { st: 0 }],
  ['db', vm => vm.db(), { dbg: 1 }],
  ['imrun', vm => { vm.ip = 0x100; vm.imrun(0x100) }, { st: 0, dbg: 0 }],
  ['runCurrent', vm => { vm.ip = 0x108; vm.runCurrent() }, { st: 0, dbg: 0 }],
  ['reset', vm => vm.reset(), { ip: 0x100, vw: 4, st: 0, dbg: 0 }],
  ['a field', vm => { vm.st = 0; vm.dbg = 0; vm.vw = 4 }, { st: 0, dbg: 0, vw: 4 }],
  [':!label', vm => vm.b4i(':a :!a'), { semi: 0x300 }],
]) test(`a scalar that a handler sets: ${name}`, () => {
  const lines = [':300', '/110 /g /120'], mk = () => {
    const x = setup()
    x.vm.addIo('q', f)
    x.run(':100 rt :108 hl :110 db')
    return x
  }
  const { vm, start, run } = mk(), rec = start()
  run(':300', "'q io")
  check(rec)
  const live = mk()
  live.run(lines.join(' : ; '), "'q io")
  assert.deepEqual(rec.edit(1, lines.join(' : ; ')), { ok: true })
  assert.deepEqual(vm.snapshot(), live.vm.snapshot())
  for (const k in want) assert.equal(vm.snapshot()[k], want[k], k)
  check(rec)
  // the fields are plain again
  assert.ok('value' in Object.getOwnPropertyDescriptor(vm, 'st'))})

test('the fields are plain again after a handler fails', () => {
  const { vm, start, run } = setup()
  vm.addOp(0xA0, 'zz', () => { vm.st = 1; throw new Error('boom') })
  const rec = start()
  assert.throws(() => run('zz'), /boom/)
  for (const k of ['ip', 'vw', 'st', 'dbg', 'onSemi'])
    assert.ok('value' in Object.getOwnPropertyDescriptor(vm, k), k)
  assert.equal(vm.st, 1)
  check(rec)})

// The words must roll the full state, also when it changes and changes back.
for (const [name, f] of [
  ['ip', vm => { vm.ip = 0x250 }], ['ip two times', vm => { vm.ip = 0x240; vm.ip = 0x250 }],
  ['st', vm => { vm.st = 7 }], ['vw', vm => { vm.vw = vm.vw === 4 ? 2 : 4 }],
  ['semi', vm => vm.b4i(':f :!f')], ['ob', vm => { vm.ob.push('x', 'y') }],
  ['ob, with a drain', vm => vm.b4i('/ox?')], ['nothing', () => {}],
]) test(`words roll both ways: a handler changes ${name}`, () => {
  for (const ticks of [true, false]) for (const b4hMode of [false, true]) {
    const { vm, start, run } = setup()
    vm.b4hMode = b4hMode
    vm.addIo('q', f)
    run(":200 :f lb 'q io rt :251 rt", ":260 :g lb 'z lb 'e io lb 'q io lb 'q io rt :300")
    const rec = start({ ticks })
    run('f', 'g', "'q io 'q io", "'a 'e io 'q io 'b 'e io", '/100')
    check(rec)
  }})

test('words roll both ways: the output buffer', () => {
  const { vm, out, start, run } = setup(), rec = start()
  vm.b4hMode = true
  run("'A 'e io")
  assert.match(last(rec), /ob push \["A"\]  once emit "A"/)
  assert.deepEqual(rec.worlds[0].net, [node('ob was', [], ['A'])])
  run("'A 'e io /ox? 'A 'e io")
  vm.b4hMode = false
  run('', "'B 'e io 'C 'e io", '1')
  assert.deepEqual(out.slice(-2), ['A', 'BC'])
  check(rec)
  assert.deepEqual(rec.edit(3, ''), { ok: true })
  check(rec)})

// A nested line that writes the same value again must write it on replay too.
test('writes of a nested line are complete on replay', () => {
  for (const [inner, first, other] of [
    [':200 "ab"', ':200 "ab" :', ':200 "zz" :'], [':200 11 22', ':200 11 22', ':200 33 44'],
    [":200 'a'b", ":200 'a'b", ":200 'c'd"], [':200 $11223344', ':200 $11223344', ':200 $55667788'],
    [':200 .i .t', ':200 .i .t', ':200 11 22'], [':200 >k :k', ':200 >k :k', ':200 >k :k :200 9 :204'],
  ]) {
    const { vm, start, run } = setup()
    vm.addIo('q', vm => vm.b4i(inner))
    const rec = start()
    run(first, "'q io")
    const ram = vm.ram.slice(0x200)
    assert.deepEqual(rec.edit(1, other), { ok: true }, inner)
    assert.deepEqual(vm.ram.slice(0x200), ram, inner)
    check(rec)
  }})

test('/C and restore in a handler replace all of the memory on replay', () => {
  for (const f of [vm => vm.b4i('/C'), (vm, s) => vm.restore(s)]) {
    const { vm, start, run } = setup(), empty = vm.snapshot()
    vm.addIo('q', vm => f(vm, empty))
    const rec = start()
    run(':200 11', "'q io")
    const ram = vm.ram.slice()
    assert.deepEqual(rec.edit(1, ':200 11 22'), { ok: true })
    assert.deepEqual(vm.ram, ram)
    check(rec)
  }})

test('?d and ?c at the prompt do not look like a pop and a push', () => {
  const { start, run } = setup(), rec = start()
  run('1 ?d ?c ?i')
  assert.match(last(rec), /word "\?d"\n  word "\?c"\n  word "\?i"\n/)})

// The frame of a command is left out only when nothing but the last rt uses it.
for (const [name, op, shown] of [
  ['peeks at the frame', vm => vm.dput(vm.ctos()), true],
  ['pops the frame and puts it back', vm => vm.cput(vm.cpop()), true],
  ['pops the 0 and puts another one', vm => { vm.cpop(); vm.cput(0); vm.dput(1) }, true],
  ['changes the return address directly', vm => { vm.cs[vm.cs.length-2] = 0x180 }, true],
  ['underflows cs', vm => { vm.cpop(); vm.cpop(); vm.cpop(); vm.cput(0x100); vm.cput(0) }, true],
  ['pushes and pops above the frame', vm => { vm.cput(5); vm.cpop() }, false],
  ['runs another command, which also halts this one', vm => vm.imrun(0x150), true],
  ['does not use cs', vm => vm.dput(1), false],
]) test(`frame: a custom op that ${name}`, () => {
  const { vm, start, run } = setup()
  vm.addOp(0xA0, 'zz', () => op(vm))
  run(':150 c1 rt', ':140 :f zz rt', ':160 :g zz zz c1 zp rt')
  const rec = start()
  for (const l of ['f', 'g']) {
    run('/R', l)
    assert.equal(/cs push \[100 0\]\n/.test(last(rec)), shown, last(rec))
  }
  check(rec)})

test('frame: vm ops that use the frame', () => {
  const { start, run } = setup()
  run(':140 :f cd dc rt', ':150 :g cd zp c0 dc rt')
  const rec = start()
  for (const l of ['f', 'g']) { run(l); assert.match(last(rec), /cs push \[100 0\]/) }
  check(rec)})
