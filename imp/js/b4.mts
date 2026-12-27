// b4 virtual machine - typescript edition

import type { B4Snapshot } from './b4-trace.mjs'

type OutputFunction = (msg: string) => void;
type IoHandler = (vm: B4VM) => void;

function err(s: string): never { throw new Error(s) }

// ops: select code op where !code=(list "%2H") format op where index > 127 from mb4.TBL
//  ", " fuse (list "%u = %i") format ops
const
AD = 128, SB = 129, ML = 130, DV = 131, MD = 132, SH = 133,
AN = 134, OR = 135, XR = 136, NT = 137, EQ = 138, LT = 139,
DU = 140, SW = 141, OV = 142, ZP = 143, DC = 144, CD = 145,
RB = 146, RI = 147, WB = 148, WI = 149, LB = 150, LI = 151,
RS = 152, LS = 153,
JM = 154, HP = 155, H0 = 156, CL = 157, RT = 158, NX = 159,
TM = 190, CV = 191,
C0 = 192, C1 = 193,
C2 = 246, N1 = 247, C4 = 248,
IO = 253, DB = 254, HL = 255

// ", " fuse (list "op[%u]='%s'") format select code code from ops
const op: (string | undefined)[] = Array(256)
op[ 0]='..'
op[AD]='ad'; op[SB]='sb'; op[ML]='ml'; op[DV]='dv'; op[MD]='md'; op[SH]='sh'
op[AN]='an'; op[OR]='or'; op[XR]='xr'; op[NT]='nt'; op[EQ]='eq'; op[LT]='lt'
op[DU]='du'; op[SW]='sw'; op[OV]='ov'; op[ZP]='zp'; op[DC]='dc'; op[CD]='cd'
op[RB]='rb'; op[RI]='ri'; op[WB]='wb'; op[WI]='wi'; op[LB]='lb'; op[LI]='li'
op[RS]='rs'; op[LS]='ls'
op[JM]='jm'; op[HP]='hp'; op[H0]='h0'; op[CL]='cl'; op[RT]='rt'; op[NX]='nx'
op[TM]='tm'; op[CV]='cv'
op[C0]='c0'; op[C1]='c1'
op[C2]='c2'; op[N1]='n1'; op[C4]='c4'
op[IO]='io'; op[DB]='db'; op[HL]='hl'
for (let i=0;i<32;i++) {
  let c=String.fromCharCode(64+i);
  if (i>0) op[i]=`^${c}`;
  op[i+32]=`@${c}`; op[i+64]=`!${c}`; op[i+96]=`+${c}` }

const REGS="@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\\]^_"
const rega=(c: string): number => 4*(c.charCodeAt(0)-64)
const HERE=rega('_')

// helper routines
const hex=(b: number): string => b.toString(16).toUpperCase()
const hexp=(b: number, w: number): string => hex(b).padStart(w,'0')
const isHex=(s: string): boolean => /^-?[0-9A-F]+$/.test(s)
const isRegOp=(s: string): boolean => s.length===2 && /[+`@:?!^][@A-Z[\\\]^_]/.test(s)

function tokenize(line: string): string[] {
  const tokens: string[] = [];
  let i = 0;
  while (i < line.length) {
    while (i < line.length && line[i] === ' ') i++;
    if (i >= line.length) break;
    if (line[i] === '"' || (line[i] === '.' && line[i+1] === '"')) {
      let start = i;
      if (line[i] === '.') i++; // skip the dot prefix
      i++; // skip opening quote
      while (i < line.length && line[i] !== '"') i++;
      tokens.push(line.slice(start, ++i));
    } else {
      let start = i;
      while (i < line.length && line[i] !== ' ') i++;
      tokens.push(line.slice(start, i));
    }
  }
  return tokens;
}

interface StacksFormat {
  cs: string;
  ds: string;
}

// What a recorder does for the vm. See b4-recorder.mts.
export interface B4Recording {
  readonly stopped: boolean
  line(line: string, run: () => void): void
  word(tok: string): void
  print(msg: string): void
  tick(run: () => void): void
  enter(): void
  leave(): void
  effect(verb: 'emit' | 'op', name: string, run: () => void, skip?: () => void): void
  read(text: string): void
}

export class B4VM {
  rec: B4Recording | null = null; // the recorder, if there is one
  _dlow = 0;                      // the lowest depth of ds that an op used
  _clow = 0;                      // the same for cs
  _wrote: Set<number> | null = null;            // the addresses that an op wrote
  _sees: ((addr: number) => void) | null = null; // called for each byte that an op reads
  // Called for state that is read, or replaced, as a whole: ds, cs, ob, and
  // names (labels and fwds). The recorder watches ip, vw, st, dbg, and
  // onSemi itself, so they need no call here.
  _holds: ((...what: string[]) => void) | null = null;
  ip: number;
  cs: number[];
  ds: number[];
  vw: number;
  st: number;
  dbg: number;
  ram: Uint8Array;
  ob: string[];
  b4hMode: boolean;
  out: OutputFunction;
  onBye: (() => void) | null;
  onSemi: (() => void) | null;
  onClear: (() => void) | null;
  // If set, this gets each problem that b4i finds and does not throw, such as
  // an unknown token. Then the vm does not print it, or write it to the console.
  onError: ((msg: string) => void) | null;
  onTerm: (ch: string) => void; // what the terminal op `tm` does with a character
  private _savedHere: number;
  private _conb: Map<string, number>;
  private _cobn: Map<number, string>;
  private _cobf: Map<number, () => void>;
  private _labels: Record<string, number>;
  private _fwds: {key: string, at: number}[];
  private _ioHandlers: Map<string, IoHandler>;
  private _ioEmits: Set<string> = new Set();

  constructor() {
    this.ip = 0x100
    this.cs = []
    this.ds = []
    this.vw = 4
    this.st = 0
    this.dbg = 0 // debug flag
    this.ram = new Uint8Array(4096).fill(0)
    this.ob = [] // output buffer
    this.b4hMode = false
    this._wi(rega("_"), 0x100)
    this._conb = new Map() // custom op name -> byte
    this._cobn = new Map() // custom op byte -> name
    this._cobf = new Map() // custom op byte -> func
    this._labels = {}
    this._fwds = []
    this._ioHandlers = new Map()
    this.out = console.log;
    this.onBye = null;
    this.onSemi = null;
    this.onClear = null;
    this.onError = null;
    this.onTerm = ch => console.log(ch);
    this._savedHere = 0;
  }

  reset(): void {
    this._holds?.('ds', 'cs')
    this.ip = 0x100; this.vw = 4; this.st = 0; this.dbg = 0
    this.cs=[]; this.ds=[]
  }

  clear(): void {
    if (this.onClear) this._effect('op', '/C', () => this.onClear!(), () => {})
    this.reset()
    this._holds?.('names')
    this._wroteAll()
    this.ram = new Uint8Array(this.ram.length)
    this._labels = {}
    this._fwds = []
  }

  names(): Pick<B4Snapshot, 'labels' | 'fwds'> {
    return { labels: { ...this._labels }, fwds: this._fwds.map(f => ({ ...f })) }
  }

  scalars(): Pick<B4Snapshot, 'ip' | 'vw' | 'st' | 'dbg' | 'semi'> {
    return { ip: this.ip, vw: this.vw, st: this.st, dbg: this.dbg,
             semi: this.onSemi ? this._savedHere : undefined }
  }

  private _wroteAll(): void {
    if (this._wrote) for (let i=0; i<this.ram.length; i++) this._wrote.add(i)
  }

  snapshot(): B4Snapshot {
    this._holds?.('ds', 'cs', 'ob', 'names')
    if (this._sees) for (let i=0; i<this.ram.length; i++) this._sees(i)
    return this._snapshot()
  }

  // the same, but not noted as a read. Only the recorder calls this.
  _snapshot(): B4Snapshot {
    return {
      ram: new Uint8Array(this.ram),
      ds: [...this.ds], cs: [...this.cs], ob: [...this.ob],
      ...this.scalars(), ...this.names() }
  }

  // Put a snapshot into this vm. The host handlers do not change.
  // Older snapshots have no st, dbg, ob, or semi.
  restore(snap: any): void {
    this._holds?.('ds', 'cs', 'ob', 'names')
    this._wroteAll()
    this._restore(snap)
  }

  // the same, but not noted as a write. Only the recorder calls this.
  _restore(snap: any): void {
    this.ram = new Uint8Array(snap.ram)
    this.ds = [...snap.ds]; this.cs = [...snap.cs]
    this.ip = snap.ip; this.vw = snap.vw
    this.st = snap.st ?? 0; this.dbg = snap.dbg ?? 0
    this.ob = [...snap.ob ?? []]
    this._labels = { ...snap.labels }
    this._fwds = snap.fwds.map((f: any) => ({ ...f }))
    this.onSemi = null
    if (snap.semi !== undefined) this._armSemi(snap.semi)
  }

  static fromSnapshot(snap: any): B4VM {
    const vm = new B4VM()
    vm.restore(snap)
    return vm
  }

  // the next `;` puts HERE back to this address
  private _armSemi(here: number): void {
    this._savedHere = here
    this.onSemi = () => { this._wi(HERE, this._savedHere) }
  }

  // recorder hooks
  private _print(msg: string): void {
    if (this.rec) this.rec.print(msg); else this.out(msg)
  }
  private _complain(msg: string, show: () => void = () => this._print(msg)): void {
    if (this.onError) this.onError(msg); else show()
  }
  private _warn(msg: string): void { this._complain(msg, () => console.warn(msg)) }
  private _effect(verb: 'emit' | 'op', name: string, run: () => void, skip?: () => void): void {
    if (this.rec) this.rec.effect(verb, name, run, skip); else run()
  }
  // an io handler calls this with the text that it read from the host
  noteRead(text: string): void { this.rec?.read(text) }

  // microcode
  private _duse(n: number): void { if (this.ds.length-n < this._dlow) this._dlow = this.ds.length-n }
  private _cuse(n: number): void { if (this.cs.length-n < this._clow) this._clow = this.cs.length-n }
  dtos(): number { this._duse(1); return this.ds[this.ds.length-1] }
  dnos(): number { this._duse(2); return this.ds[this.ds.length-2] }
  dpop(): number { this._duse(1); return this.ds.pop()! }
  ctos(): number { this._cuse(1); return this.cs[this.cs.length-1] }
  cpop(): number { this._cuse(1); return this.cs.pop()! }
  dput(x: number): this { this.ds.push(x === 0 ? 0 : x); return this } // no -0
  cput(x: number): this { this.cs.push(x); return this }
  peek(a: number, len: number): string {
    let res: string[] = []
    for (let i=0; i<len; i++) res.push(this.dis(this._rb(a++)))
    return res.join(' ')
  }
  peekHex(a: number, len: number): string {
    let res: string[] = []
    for (let i=0; i<len; i++) {
      const b = this._rb(a++)
      res.push(b.toString(16).toUpperCase().padStart(2,'0'))
    }
    return res.join(' ')
  }
  runCurrent(): void {
    this.st = 1
    this.dbg = 0
    while (this.st && !this.dbg) this.step()
  }

  // arithmetic/logic ops
  ad(): this { return this.dput(this.dpop() + this.dpop()) }
  ml(): this { return this.dput(this.dpop() * this.dpop()) }
  sb(): this { let y=this.dpop(); return this.dput(this.dpop() -y) }
  dv(): this { let y=this.dpop();
         return this.dput(Math.floor(this.dpop()/y)) }
  md(): this { let y=this.dpop(); return this.dput(this.dpop()%y) }
  sh(): this {
    const y = this.dpop()
    const x = this.dpop()
    return this.dput(y < 0 ? x >>> -y : x << y)
  }
  an(): this { return this.dput(this.dpop()&this.dpop()) }
  or(): this { return this.dput(this.dpop()|this.dpop()) }
  xr(): this { return this.dput(this.dpop()^this.dpop()) }
  nt(): this { return this.dput(~this.dpop()) }
  eq(): this { let y=this.dpop(); return this.dput(-(this.dpop()==y)) }
  lt(): this { let y=this.dpop(); return this.dput(-(this.dpop()<y)) }

  // stack ops
  zp(): this { this.dpop(); return this }
  du(): this { return this.dput(this.dtos()) }
  sw(): this { let y=this.dpop(),x=this.dpop(); return this.dput(y).dput(x) }
  ov(): this { return this.dput(this.dnos()) }
  dc(): this { return this.cput(this.dpop()) }
  cd(): this { return this.dput(this.cpop()) }

  // memory ops
  // all reads by the vm use _rb, so that a recorder sees them
  _rb(a: number): number { if (this._sees) this._sees(a); return this.ram[a] }
  // all writes by the vm use _wb, for the same reason
  _wb(a: number, b: number): void {
    a=+a // an underflow gives NaN here: no write
    if (this._wrote) this._wrote.add(a)
    this.ram[a]=b
  }
  _ri(a0: number): number {
    let a = a0+3, r = 0
    for (let i=0;i<4;i++) { r<<=8; r+=this._rb(a--) } return r
  }
  _wi(a: number, n: number): void {
    for (let i=0;i<4;i++) { this._wb(a++, n&0xff); n>>=8 }
  }

  // _gr: get register
  _gr(r: string): number { return this._ri(rega(r)) }
  // _sr: set register
  _sr(r: string, x: number): void { this._wi(rega(r), x) }

  wb(): this { let a=this.dpop(); this._wb(a, this.dpop()); return this }
  rb(): this { return this.dput(this._rb(this.dpop())) }
  rs(): this { let b = this._rb(this.dpop()); return this.dput((b<<24)>>24) } // read signed byte
  ri(): this { return this.dput(this._ri(this.dpop())) }
  wi(): this { this._wi(this.dpop(), this.dpop()); return this}

  wv(): this { return this.wi() }
  rv(): this { return this.ri() }
  c0(): this { return this.dput(0) }
  c1(): this { return this.dput(1) }
  c2(): this { return this.dput(2) }
  n1(): this { return this.dput(-1) }
  c4(): this { return this.dput(4) }

  // control ops
  lb(): void { this.dput(this._rb(this.ip+1)); this.ip++; }
  ls(): void { let b = this._rb(this.ip+1); this.dput((b<<24)>>24); this.ip++ } // load signed byte
  li(): void { this.dput(this._ri(this.ip+1)); this.ip+=4; }
  _go(a: number): void { this.ip = Math.max(0x100,a)-1 }
  _i8(a: number): number { return (this._rb(a)<<24)>>24 }
  hp(): void { this._go(this.ip+this._i8(this.ip+1))}
  h0(): void { if (this.dpop()==0) this.hp(); else this.ip++ }
  jm(): void { this._go(this._ri(this.ip+1)) }
  cl(): void { this.cput(this.ip+5); this.jm() }
  rt(): void { let a = this.cpop(); if (a) this._go(a); else this.st=0 }
  nx(): void {
    if (this.ctos()>0) this.cput(this.cpop()-1)
    if (this.ctos()==0) { this.cpop(); this.ip++ }
    else this.hp()
  }

  _dpopChar(): string { return String.fromCharCode(this.dpop()) }

  // helper: read null-terminated string from ram at addr
  _readStr(addr: number): string {
    let s = ''
    for (let b; (b = this._rb(addr)) !== 0; addr++) s += String.fromCharCode(b)
    return s
  }

  // helper: write null-terminated string to ram at addr
  // (io handlers must use this, _wi, or _wb: a recorder sees these writes)
  _writeStr(addr: number, s: string): void {
    for (let i = 0; i < s.length; i++) this._wb(addr + i, s.charCodeAt(i))
    this._wb(addr + s.length, 0)
  }

  drainOutputHex(): void {
    this._holds?.('ob')
    this._print(hexp(this.ob.length & 0xFF, 2))
    for (let i = 0; i < this.ob.length; i += 16) {
      this._print(this.ob.slice(i, i + 16)
        .map((ch) => hexp(ch.codePointAt(0) ?? 0, 2))
        .join(' '))
    }
    this.ob = []
  }

  // `emits`: the handler takes one character and only prints it
  addIo(c: string, handler: IoHandler, emits = false): void {
    this._ioHandlers.set(c, handler)
    if (emits) this._ioEmits.add(c); else this._ioEmits.delete(c)
  }

  io(): void {
    let c=this._dpopChar()
    switch (c) {
    case 'e': {
      let ch = this._dpopChar(), put = (): void => { this.ob.push(ch) }
      this._effect('emit', ch, put, put)
    } break
    case 'S': { // sleep: (milliseconds --)
      this._effect('op', 'io.S', () => {
        let ms = this.dpop()
        if (ms > 0) {
          let start = Date.now()
          while (Date.now() - start < ms) { /* busy wait */ }
        }
      }, () => { this.dpop() })
    } break
    default: {
      let handler = this._ioHandlers.get(c)
      if (!handler) break
      let run = (): void => handler(this)
      if (this._ioEmits.has(c)) this._effect('emit', String.fromCharCode(this.ds[this.ds.length-1]), run, () => { this.dpop() })
      else this._effect('op', `io.${c}`, run)
    } break
    }
  }

  // terminal handler [TODO]
  tm(): void {
    let op=this._dpopChar();
    // stub emit handler for tests:
    if (op==='e') {
      let ch = this._dpopChar()
      this._effect('emit', ch, () => this.onTerm(ch), () => {})
    }
  }

  db(): void { this.dbg = 1 } // set debug flag to pause execution
  hl(): void { this.st = 0 } // halt

  addOp(opbyte: number, opname: string, opfunc: () => void): void {
    this._conb.set(opname, opbyte)
    this._cobn.set(opbyte, opname)
    this._cobf.set(opbyte, opfunc)
  }

  private _custom(opbyte: number): boolean {
    let cobf = this._cobf.get(opbyte)
    if (cobf) this._effect('op', this._cobn.get(opbyte)!, cobf)
    return !!cobf
  }

  er(r: number): void { this.cput(this.ip+1); this._go(this._ri(r)) }
  rr(r: number): void { this.dput(this._ri(r)) }
  wr(r: number): void { this._wi(r, this.dpop()) }
  ir(r: number): void { let d=this.dpop(), v=this._ri(r); this.dput(v); this._wi(r, v+d) }

  step(): void {
    if (this.rec) this.rec.tick(() => this._step()); else this._step()
  }

  private _step(): void {
    let op = this._rb(this.ip);
    if (op==0) {}
    else if (op < 0x20) this.er(4*op)
    else if (op < 0x40) this.rr(4*(op-0x20))
    else if (op < 0x60) this.wr(4*(op-0x40))
    else if (op < 0x80) this.ir(4*(op-0x60))
    else switch(op){ // TODO: use a map of bound methods instead
      case DU: this.du(); break; case SW: this.sw(); break
      case OV: this.ov(); break; case ZP: this.zp(); break
      case DC: this.dc(); break; case CD: this.cd(); break
      case AD: this.ad(); break; case SB: this.sb(); break
      case ML: this.ml(); break; case DV: this.dv(); break
      case MD: this.md(); break; case SH: this.sh(); break
      case AN: this.an(); break; case OR: this.or(); break
      case XR: this.xr(); break; case NT: this.nt(); break
      case EQ: this.eq(); break; case LT: this.lt(); break
      case RB: this.rb(); break; case RS: this.rs(); break
      case RI: this.ri(); break
      case WB: this.wb(); break; case WI: this.wi(); break
      case LB: this.lb(); break; case LS: this.ls(); break
      case LI: this.li(); break
      case JM: this.jm(); break; case HP: this.hp(); break
      case H0: this.h0(); break; case CL: this.cl(); break
      case RT: this.rt(); break; case NX: this.nx(); break
      case C0: this.c0(); break; case C1: this.c1(); break
      case C2: this.c2(); break; case N1: this.n1(); break
      case C4: this.c4(); break
      case TM: this.tm(); break // todo
      case IO: this.io(); break;
      case DB: this.db(); break; case HL: this.hl(); break
      default: this._custom(op)
    }
    this.ip++
  }

  asm(x: string): number {
    if (/^-?[0-9A-F]+$/.test(x)) return parseInt(x,16)
    let res = op.indexOf(x)
    if (res == -1) {
      let customOp = this._conb.get(x)
      if (customOp === undefined) err(`unknown token: ${x}`)
      res = customOp
    }
    return res
  }

  dis(x: number): string {
    //if (x>=32 && x<0x7F) return `'${String.fromCharCode(x)}`
    return op[x] || this._cobn.get(x) || x.toString(16).padStart(2,'0').toUpperCase()
  }

  fmtStack(which: 'cs' | 'ds'): string {
    this._holds?.(which)
    return `${which}: [${this[which].map(hex).join(' ')}]`
  }
  fmtStacks(): StacksFormat {
    return {
      cs: this.fmtStack('cs'),
      ds: this.fmtStack('ds')
    }
  }
  fmtIp(): string { return `ip: ${hex(this.ip)}` }

  isRegLabel(x: string): boolean { return x.length==2 && x[0]==':' && REGS.includes(x[1]) }
  here(): number { return this._gr("_") }
  regHere(x: string): number { let a=this.here(); this._wi(rega(x),a); return a }
  labelHere(s: string): number {
    let a = this.here();
    this._holds?.('names')
    this._labels[s] = a;
    // resolve forward references
    this._fwds = this._fwds.filter(fw => {
      if (fw.key === s) { this._wi(fw.at, a); return false; }
      return true;
    });
    return a;
  }

  imrun(a: number): void {
    this.st=1; this.dbg=0; this.cput(this.ip); this.cput(0); this.ip=a;
    this.rec?.enter()
    while (this.st && !this.dbg) this.step()
    if (!this.dbg) this.ip = this.cpop()
    this.rec?.leave()
  }

  // assemble ops to address a0. return byte count
  assemble(a0: number, ops: string): number {
    let toks = ops.split(' ');
    for (let i=0; i<toks.length; i++) this._wb(a0+i, this.asm(toks[i]));
    return toks.length
  }

  // hp is a "here" pointer (generally HERE or THERE)
  // we write to the address in this pointer, then increment it
  asmVia(hp: number, ops: string): void {
    let a=this._ri(hp), n=this.assemble(a, ops); this._wi(hp,a+n)
  }

  // assembler helper functions for labels
  asmCall(hp: number, a: number): void {
    this.asmVia(hp, `cl`); let addr=this._ri(hp); this._wi(addr, a); this._wi(hp, addr+4)
  }
  asmInt(hp: number, a: number): void {
    let addr=this._ri(hp); this._wi(addr, a); this._wi(hp, addr+4)
  }
  asmGet(hp: number, a: number): void {
    this.asmVia(hp, `li`); let addr=this._ri(hp); this._wi(addr, a); this._wi(hp, addr+4); this.asmVia(hp, `ri`)
  }
  asmSet(hp: number, a: number): void {
    this.asmVia(hp, `li`); let addr=this._ri(hp); this._wi(addr, a); this._wi(hp, addr+4); this.asmVia(hp, `wi`)
  }
  asmInc(_hp: number, _a: number): never {
    err(`+label not supported (only +Register works)`)
  }

  b4i(line: string): void {
    let bye = false
    if (this.rec) this.rec.line(line, () => { bye = this._b4i(line) })
    else bye = this._b4i(line)
    if (bye && this.onBye) this.onBye()
  }

  // Run one line. The result is true after /q. Only b4i and the recorder call this.
  _b4i(line: string): boolean {
    const IMM=0, ASM=1, CMT=2, BYE=3;
    let state=IMM, hp=HERE;
    for (let tok of tokenize(line)) {
      let t = tok[0];
      this.rec?.word(tok);
      if (state===CMT || t==="#") state = CMT;
      else if (tok===';' && state===ASM) {
        state = IMM;
        if (this.onSemi) { this.onSemi(); this.onSemi = null; }
      }
      else if (t===':' && tok.length > 2 && tok[1]==='!') {
        state = ASM;
        let name = tok.slice(2);
        if (Object.hasOwn(this._labels, name)) {
          this._armSemi(this._ri(hp));
          this._wi(hp, this._labels[name]);
        } else this._complain(`unknown label: ${name}`)
      }
      else if (t==='"' || (t==='.' && tok[1]==='"')) { // string
        let a = this.here();
        let start = t==='"' ? 1 : 2; // skip quote or dot+quote
        let len = tok.length - start - 1; // exclude closing quote
        if (t==='.') this._wb(a++, len); // length prefix
        for (let i = start; i < tok.length - 1; i++) this._wb(a++, tok.charCodeAt(i));
        this._sr("_", a);
      }
      else if (isRegOp(tok)) {
        let r = rega(tok[1]);
        if (t==="?") this._print(hexp(this._ri(r),8))
        else if (t===":") {
          this.regHere(tok[1])
          if (r==rega('\\')) this._go(this._gr('\\')+1);
          state=ASM
        }
        else if (state===ASM) this.asmVia(hp, t==='`' ? `lb ${tok[1]}` : tok)
        else switch(t) {
          case "`": this.dput(r); break;
          case "^": this.imrun(this._ri(r)); break;
          case "@": this.rr(r); break;
          case "!": this.wr(r); break;
          case "+": this.ir(r); break;
          default: this._warn(`Matched Unknown RegOp: ${tok}`)
        }
      }
      else if (t==="/") {
        if (tok==="/q") state=BYE
        else if (tok==="/ox?") this.drainOutputHex()
        else if (tok==="/" || tok==="/s") this.step()
        else if (tok==="/C") this.clear()
        else if (tok==="/R") this.reset()
        else if (tok==="/g" || tok==="//") this.runCurrent()
        else if (tok==="/e") {} // TODO run to end
        else if (tok==="/p") { // print all definitions
          for (let [name, addr] of Object.entries(this._labels)) {
            this._print(`${hexp(addr, addr <= 0xFFFF ? 4 : 8)}:${name}`)
          }
        }
        else if (tok==="/f") { // print forward references
          for (let fw of this._fwds) {
            this._print(`${hexp(fw.at, 4)}>${fw.key}`)
          }
        }
        else {
          if (state===ASM) err(`can't use ${tok} in asm mode`)
          let w = tok.slice(1),
              a = ( Object.hasOwn(this._labels, w) ? this._labels[w]
                    : isHex(w) ? parseInt(w, 16)
                    : w.length==1 && REGS.includes(w) ? this._ri(rega(w))
                    : err(`invalid address for '/': ${tok}`))
          this._go(a+1)
        }
      }
      else if (t==="?") switch(tok) {
        case '?c': this._print(this.fmtStack('cs')); break;
        case '?d': this._print(this.fmtStack('ds')); break;
        case '?i': this._print(this.fmtIp()); break;
        default:
          let a = tok.slice(1);
          if (a.endsWith('x') && isHex(a.slice(0,-1))) this._print(this.peekHex(parseInt(a.slice(0,-1),16), 16))
          else if (Object.hasOwn(this._labels, a)) this._print(hexp(this._labels[a],8) + ' ' + this.peek(this._labels[a], 16))
          else if (isHex(a)) this._print(this.peek(parseInt(a,16), 16))
          else this._complain(`?.no: ${tok}`)
      }
      else if (t==="$") {
        let a = tok.slice(1);
        if (Object.hasOwn(this._labels, a)) {
          if (state===ASM) { } // TODO: assemble the label
          else this.dput(this._labels[a])
        }
        else if (isHex(a)) { // u32 hex value
          let v = parseInt(a, 16);
          if (state===ASM) {
            let addr = this._ri(hp);
            this._wi(addr, v);
            this._wi(hp, addr + 4);
          }
          else this.dput(v)
        }
        else this._complain(`\$.no: ${tok}`)
      }
      else if (t===":") {
        state = ASM; let a = tok.slice(1);
        if (tok==="::") {} //  ok. assemble from here
        else if (tok===":") {} // just enter ASM mode at current HERE
        else if (a.startsWith('+') && isHex(a.slice(1))) this._wi(hp, this._ri(hp) + parseInt(a.slice(1), 16))
        else if (isHex(a)) this._wi(hp, parseInt(a, 16))
        else this.labelHere(a)
      }
      else if (t==="'") {
        let a = this._ri(hp);
        for (let ch of tok.slice(1).split("'")) {
          let c: number;
          if (ch.length == 0) c=32
          else if (ch.length==1) c =ch.codePointAt(0)!
          else err(`invalid literal: '${ch}`)
          if (state===ASM) this._wb(a++, c)
          else this.dput(c)
        }
        if (state===ASM) this._wi(hp,a)
      }
      else if (tok==="..") { if (state===ASM) this.asmVia(hp, "00"); else {} }
      else if (t===".") {
        // TODO: test for error when not in ASM mode
        if (state===ASM) this.macro(hp, tok)
        else this._complain(`not in asm mode: ${tok}`)
      }
      else if (t===">") { // forward reference
        if (state!==ASM) err(`forward references only allowed in asm mode: ${tok}`)
        let label = tok.slice(1);
        let a = this._ri(hp);
        this._fwds.push({key: label, at: a});
        this._wi(a, 0); // placeholder
        this._wi(hp, a + 4);
      }
      else if (op.includes(tok)) {
        if (state===ASM) this.asmVia(hp, tok)
        else try { (this as any)[tok]() }
        catch (e: any) { if (this.rec?.stopped) throw e;
                    this._complain(String(e?.message ?? e), () => {
                      console.log('tried running op:', tok);
                      console.log(op); console.error(e) }) }
      }
      else if (this._conb.has(tok)) {
        if (state===ASM) this.asmVia(hp, tok)
        else {
          if (!this._custom(this._conb.get(tok)!)) this._complain(`custom op has no function: ${tok}`)
        }
      }
      else if (isHex(tok)) {
        if (state===ASM) this.asmVia(hp, tok)
        else this.dput(parseInt(tok,16))
      }
      else if (Object.hasOwn(this._labels, tok)) {
        if (state===ASM) this.asmCall(hp, this._labels[tok])
        else this.imrun(this._labels[tok])
      }
      else if ('`@!+'.includes(t)) {
        if (Object.hasOwn(this._labels, tok.slice(1))) {
          let a = this._labels[tok.slice(1)];
          switch (t) { // TODO: all of the asmXXX things (regs are handled above)
          case "`":
            if (state===ASM) this.asmInt(hp, a); else this.dput(a)
            break
          case "@":
            if (state===ASM) this.asmGet(hp, a); else {this.dput(a); this.ri()}
            break;
          case "!":
            if (state===ASM) this.asmSet(hp, a); else {this.dput(a); this.wi()}
            break;
          case "+":
            if (state===ASM) this.asmInc(hp, a); else {this._warn(`TODO: +label: ${tok}`)}
            break;
          }
        }
        else this._complain(`unknown label: ${tok}`);
      }
      else this._complain(`unknown token: ${tok}`);
    }
    // done with line, now dump output:
    if (!this.b4hMode) this._holds?.('ob')
    if (this.ob.length && !this.b4hMode) { this._print(this.ob.join("")); this.ob=[] }
    if (state!==BYE) return false
    if (this.onBye) this._effect('op', '/q', () => {}, () => {})
    return true
  }

  macro(hp: number, tok: string): void {
    const A = (s: string) => this.asmVia(hp, s)
    const M = (s: string) => this.macro(hp, s)
    const TO = (a: number) => {
      let slot = this.dpop(), dist = (a-slot)+1
      if (dist < 0) this._warn("invalid forward hop")
      else if (dist > 126) this._warn(`hop too far! dist: ${dist}`)
      else this._wb(slot, dist)
    }
    const HR = (): number => this._ri(hp) // read the here-pointer
    const HH = (): void => TO(HR())  // hop here
    const BK = (): void => { let dist=this.dpop()-HR(); EB(dist+1) } // back
    const EB = (x: number): void => { let a=HR(); this._wb(a, x); this._wi(hp, a+1) } // emit byte
    const EI = (x: number): void => { let a=HR(); this._wi(a, x); this._wi(hp, a+4) } // emit int
    switch (tok) {
    case '._': this.dput(HR()); A(".."); break // emit blank, leaving addr on stack
    case '..': A(tok); break
    // -- if/else/then: cond .i if-body .e .else-body .t
    case '.i': A("h0"); M("._"); break
    case '.e': A("hp"); M("._"); this.sw(); HH(); break
    case '.t': HH(); break
    // -- while loops: .w cond .d body .o
    case '.w': this.dput(HR()); break
    case '.d': A("h0"); M("._"); break
    case '.o': A("hp");this.sw();BK();HH(); break// hop to .w, tell .d where to exit
    // -- for/next
    case '.f': A("dc"); this.dput(HR()); break
    case '.n': A("nx"); BK(); break
    // linked list builder
    case '.^': let a=HR(); EI(this._gr("^")); this._sr("^", a); break
    default: err(`.no: ${tok}`)
    }
  }
}

const vm = new B4VM()

export function b4i(line: string): void { vm.b4i(line) }
