# 16384 B4 machines in a window on the Windows desktop. The left half is
# the grid: each square is one machine. A click there attaches the repl.
# The right half is that repl. Keys typed in the window go to the gold
# square. In this window @@ stores that machine's id, y * 128 + x.
# @X is the column, 0 on the left. @Y is the row, 0 at the top.
# Each square runs one pixel and stores the color in register A.
# Real increases as @Y falls; imaginary increases with @X.
# /u hex arms every machine in ti (calculator mode). The high byte says
# what the low 24 bits are: 0 runs that opcode, 1 pushes an unsigned
# number, 2 pushes a signed one. 0 itself is a no-op. Vo stays offline.
# /all sends one b4i line to every machine. Letters arrive lower case, so
# a two-character register word such as ?a or !a is read as ?A or !A.
# ?d ?c ?s and ?i stay queries.
import Base
import ./vm.bend as V
import ./text.bend as T
import ./b4i.bend as I
import ./font.bend as F

def Poll.stdin(+max: U32) -> IO(String):
  import "./poll_stdin.c"
  import "./poll_stdin.js"

# Each machine keeps its own label map. A label is an address in the memory
# of one machine, and the same line can assemble at a different address in
# another machine.
type Grid is Type:
  Cell{vm: V.VM, labels: Map<&2, U32>}
  Quad{tl: Grid, tr: Grid, bl: Grid, br: Grid}

type Board is Type:
  Board{grid: Grid, x: U32, y: U32, uniform: U32}

type Way is Data:
  TL{}
  TR{}
  BL{}
  BR{}

type Path is Type:
  End{}
  Go{way: Way, rest: Path}

type Desk is Type:
  Desk{board: Board, assembling: Bool, report: String, quit: Bool, pending: String, input: String, lines: List<&2, String>}

def machine_id(+x: U32, +y: U32) -> U32:
  U32.add(U32.mul(y, 128), x)

# One pixel from @X and @Y. n reaches 64 inside the set. Outside,
# (n - 1) mod 7 picks white, two golds, then four blues.
def code() -> List<&2, U32>:
  56 <> 165 <> 151 <> 6 <> 131 <> 193 <> 60 <> 162 <> 151 <> 0 <> 0 <> 192 <> 191 <> 160 <> 68 <> 151 <> 0 <> 0 <> 128 <> 63 <> 57 <> 165 <> 151 <> 6 <> 131 <> 193 <> 60 <> 162 <> 161 <> 67 <> 192 <> 65 <> 192 <> 66 <> 192 <> 69 <> 37 <> 150 <> 64 <> 138 <> 137 <> 156 <> 66 <> 33 <> 140 <> 162 <> 34 <> 140 <> 162 <> 160 <> 151 <> 0 <> 0 <> 128 <> 64 <> 164 <> 156 <> 33 <> 33 <> 140 <> 162 <> 34 <> 140 <> 162 <> 33 <> 34 <> 162 <> 151 <> 0 <> 0 <> 0 <> 64 <> 162 <> 36 <> 160 <> 66 <> 161 <> 35 <> 160 <> 65 <> 37 <> 193 <> 128 <> 69 <> 154 <> 36 <> 1 <> 0 <> 0 <> 37 <> 193 <> 129 <> 150 <> 7 <> 132 <> 150 <> 2 <> 133 <> 151 <> 0 <> 2 <> 0 <> 0 <> 128 <> 147 <> 65 <> 255 <> 192 <> 65 <> 255 <> []

def poke(code: List<&2, U32>, mem: Array<U32>, +addr: U32) -> Array<U32>:
  match code:
    case Nil{}:
      mem
    case b <> rest:
      poke(rest, mem[addr] <- b, U32.add(addr, 1))

def colors(mem: Array<U32>) -> Array<U32>:
  mem = V.write_cell(mem, 512, 16777215)
  mem = V.write_cell(mem, 516, 16765469)
  mem = V.write_cell(mem, 520, 11702016)
  mem = V.write_cell(mem, 524, 4198376)
  mem = V.write_cell(mem, 528, 1910681)
  mem = V.write_cell(mem, 532, 85)
  V.write_cell(mem, 536, 51)

# @_ (byte 124) is the assembly pointer. Every machine starts with it in
# free code memory. The pixel program is at 100 and the color table ends at
# 21B, so new code starts at 300 and does not overwrite them.
def free_code() -> U32:
  768

# @X is byte 96 and @Y is byte 100. The pixel program runs to a halt
# here, so the first frame already holds the color in register A.
def fresh(+x: U32, +y: U32) -> V.VM:
  mem = colors(poke(code(), [0 : U32^12n], 256))
  mem = V.write_cell(mem, 0, machine_id(x, y))
  mem = V.write_cell(mem, 96, x)
  mem = V.write_cell(mem, 100, y)
  mem = V.write_cell(mem, 124, free_code())
  V.run(4096n, V.VM{mem, [], [], 256, V.Control{V.Ru{}, V.Clear{}, 0}, ""})

def idle() -> V.VM:
  V.VM{V.write_cell([0 : U32^12n], 124, free_code()), [], [], 256, V.Control{V.Ti{}, V.Clear{}, 0}, ""}

def span(+n: Nat) -> U32:
  match n:
    case 0n:
      1
    case 1n+p:
      U32.add(span(p), span(p))

def no_labels() -> Map<&2, U32>:
  Map.new(&2, U32)

# A cell with no program, for a place in the tree that has no machine.
def spare() -> Grid:
  Cell{idle(), no_labels()}

def grow(+d: Nat, +ox: U32, +oy: U32) -> Grid:
  match d:
    case 0n:
      Cell{fresh(ox, oy), no_labels()}
    case 1n+p:
      +step = span(p)
      a b c d = grow(p, ox, oy) grow(p, U32.add(ox, step), oy) grow(p, ox, U32.add(oy, step)) grow(p, U32.add(ox, step), U32.add(oy, step))
      Quad{a, b, c, d}

# Register A is the square's color, 0xAARRGGBB. The window draws the
# low 24 bits, so the top byte does not change opacity.
def ink(on: Bool, +shade: U32) -> U32:
  match on:
    case True{}:
      16763904
    case False{}:
      U32.and(shade, 16777215)

# A 24-bit sign lives in bit 23. The high byte of the uniform is the kind.
def sign24(+n: U32) -> U32:
  +low = U32.and(n, 16777215)
  Bool.pick(U32, U32.is_ne(U32.and(low, 8388608), 0), U32.or(low, 4278190080), low)

def run_op(+op: U32, vm: V.VM) -> V.VM:
  match op:
    case 0:
      vm
    case _:
      V.execute(op, vm)

def perform(+kind: U32, +n: U32, vm: V.VM) -> V.VM:
  match kind:
    case 0:
      run_op(U32.and(n, 255), vm)
    case 1:
      V.push(vm, U32.and(n, 16777215))
    case 2:
      V.push(vm, sign24(n))
    case _:
      vm

def deliver_go(idle: Bool, +n: U32, vm: V.VM) -> V.VM:
  match idle:
    case True{}:
      vm
    case False{}:
      perform(U32.shrn(n, 24n), n, vm)

# Ti listens. Ru keeps stepping. Zero is the idle no-op, so a quiet
# frame does not touch a waiting machine.
def deliver(+n: U32, vm: V.VM) -> V.VM:
  deliver_go(U32.is_zero(n), n, vm)

def listen(+n: U32, vm: V.VM) -> V.VM:
  match vm:
    case V.VM{mem, ds, cs, ip, V.Control{V.Ti{}, reason, at}, output}:
      deliver(n, V.VM{mem, ds, cs, ip, V.Control{V.Ti{}, reason, at}, output})
    case V.VM{mem, ds, cs, ip, V.Control{V.Ru{}, reason, at}, output}:
      V.tick(V.VM{mem, ds, cs, ip, V.Control{V.Ru{}, reason, at}, output})
    case V.VM{mem, ds, cs, ip, control, output}:
      V.VM{mem, ds, cs, ip, control, output}

def shade(vm: V.VM, on: Bool) -> V.VM & U32:
  V.VM{mem, ds, cs, ip, control, output} = vm
  V.pair(Array<U32>, U32, V.VM & U32, V.read_cell(mem, 4), mem => a => (
    (V.VM{mem, ds, cs, ip, control, output}, ink(on, a))
  ))

# Only the marked machine has a console. Any other machine drops its output
# each frame, so the text cannot grow without bound.
def hush(on: Bool, vm: V.VM) -> V.VM:
  match on:
    case True{}:
      vm
    case False{}:
      V.VM{mem, ds, cs, ip, control, output} = vm
      V.VM{mem, ds, cs, ip, control, ""}

def painted(vm: V.VM, +on: Bool, +uniform: U32) -> V.VM & U32:
  shade(hush(on, listen(uniform, vm)), on)

def as_cell(got: V.VM & U32, labels: Map<&2, U32>) -> Grid & Image:
  (vm, col) = got
  (Cell{vm, labels}, Pix{col})

def cell_at(vm: V.VM, labels: Map<&2, U32>, +ox: U32, +oy: U32, +sx: U32, +sy: U32, +uniform: U32) -> Grid & Image:
  as_cell(painted(vm, Bool.and(U32.is_eq(ox, sx), U32.is_eq(oy, sy)), uniform), labels)

def join(wa: Grid & Image, wb: Grid & Image, wc: Grid & Image, wd: Grid & Image) -> Grid & Image:
  (ga, ia) = wa
  (gb, ib) = wb
  (gc, ic) = wc
  (gd, id) = wd
  (Quad{ga, gb, gc, gd}, Qua{ia, ib, ic, id})

def sink(vm: V.VM) -> U32:
  V.VM{mem, ds, cs, ip, control, output} = vm
  0

def discard(grid: Grid) -> U32:
  match grid:
    case Cell{vm, labels}:
      sink(vm)
    case Quad{tl, tr, bl, br}:
      a b c d = discard(tl) discard(tr) discard(bl) discard(br)
      U32.add(U32.add(a, b), U32.add(c, d))

def frame(+d: Nat, +ox: U32, +oy: U32, +sx: U32, +sy: U32, +uniform: U32, grid: Grid) -> Grid & Image:
  match d grid:
    case 0n Cell{vm, labels}:
      cell_at(vm, labels, ox, oy, sx, sy, uniform)
    case 0n Quad{tl, tr, bl, br}:
      gone = discard(Quad{tl, tr, bl, br})
      cell_at(idle(), no_labels(), ox, oy, sx, sy, uniform)
    case 1n+p Cell{vm, labels}:
      cell_at(vm, labels, ox, oy, sx, sy, uniform)
    case 1n+p Quad{tl, tr, bl, br}:
      +step = span(p)
      wa wb wc wd = frame(p, ox, oy, sx, sy, uniform, tl)
        frame(p, U32.add(ox, step), oy, sx, sy, uniform, tr)
        frame(p, ox, U32.add(oy, step), sx, sy, uniform, bl)
        frame(p, U32.add(ox, step), U32.add(oy, step), sx, sy, uniform, br)
      join(wa, wb, wc, wd)

def as_u32(n: Nat) -> U32:
  match n:
    case 0n:
      0
    case 1n+p:
      U32.add(as_u32(p), 1)

def as_nat(n: U32) -> Nat:
  match n:
    case 0:
      0n
    case 1:
      1n
    case 2:
      2n
    case 4:
      4n
    case _:
      0n

def inkbit(on: Bool, fg: U32, bg: U32) -> U32:
  match on:
    case True{}:
      fg
    case False{}:
      bg

def gpix(+n: Nat, +ox: Nat, +oy: Nat, +ch: U32, +fg: U32, +bg: U32) -> Image:
  match n:
    case 0n:
      Pix{inkbit(U32.is_ne(U32.and(U32.shrn(F.glyph(ch, as_u32(oy)), ox), 1), 0), fg, bg)}
    case 1n+p:
      +step = span(p)
      a b c d = gpix(p, ox, oy, ch, fg, bg)
        gpix(p, Nat.add(ox, as_nat(step)), oy, ch, fg, bg)
        gpix(p, ox, Nat.add(oy, as_nat(step)), ch, fg, bg)
        gpix(p, Nat.add(ox, as_nat(step)), Nat.add(oy, as_nat(step)), ch, fg, bg)
      Qua{a, b, c, d}

def glyph_image(+ch: U32) -> Image:
  match ch:
    case 32:
      Pix{1713186}
    case 1:
      Pix{8383487}
    case _:
      gpix(3n, 0n, 0n, ch, 15263976, 1713186)

def drop_text(text: String) -> String:
  match text:
    case SNil{}:
      ""
    case SCon{c, rest}:
      drop_text(rest)

def drop_lines(lines: List<&2, String>) -> U32:
  match lines:
    case Nil{}:
      0
    case h <> t:
      gone = drop_text(h)
      drop_lines(t)

def str_at(text: String, n: U32) -> U32:
  match text n:
    case SNil{} _:
      32
    case SCon{Chr{c}, rest} 0:
      gone = drop_text(rest)
      c
    case SCon{Chr{c}, rest} k:
      str_at(rest, U32.sub(k, 1))

def line_at(lines: List<&2, String>, row: U32) -> String:
  match lines row:
    case Nil{} _:
      ""
    case h <> t 0:
      gone = drop_lines(t)
      h
    case h <> t k:
      gone = drop_text(h)
      line_at(t, U32.sub(k, 1))

# Row 63 is the entry line. Above it, line 0 (the newest) sits on row 62.
def on_entry(+row: U32) -> Bool:
  U32.is_eq(row, 63)

def above(+row: U32) -> U32:
  U32.sub(62, row)

def show_entry(here: Bool, +col: U32, +row: U32, +lines: List<&2, String>, +entry: String) -> U32:
  match here:
    case True{}:
      gone = drop_lines(lines)
      str_at(entry, col)
    case False{}:
      quiet = drop_text(entry)
      str_at(line_at(lines, above(row)), col)

def cell_char(+col: U32, +row: U32, +lines: List<&2, String>, +entry: String) -> U32:
  show_entry(on_entry(row), col, row, lines, entry)

def console(+n: Nat, +ox: U32, +oy: U32, +lines: List<&2, String>, +entry: String) -> Image:
  match n:
    case 0n:
      Pix{1713186}
    case 3n:
      glyph_image(cell_char(U32.shrn(ox, 3n), U32.shrn(oy, 3n), lines, entry))
    case 1n+p:
      +step = span(p)
      a b c d = console(p, ox, oy, lines, entry)
        console(p, U32.add(ox, step), oy, lines, entry)
        console(p, ox, U32.add(oy, step), lines, entry)
        console(p, U32.add(ox, step), U32.add(oy, step), lines, entry)
      Qua{a, b, c, d}

def drop_events(events: List<&1, Event>) -> U32:
  match events:
    case Nil{}:
      0
    case other <> rest:
      drop_events(rest)

def bit_at(+n: U32, +shift: Nat) -> Bool:
  U32.is_eq(U32.and(U32.shrn(n, shift), 1), 1)

def way(hy: Bool, hx: Bool) -> Way:
  match hy hx:
    case False{} False{}:
      TL{}
    case False{} True{}:
      TR{}
    case True{} False{}:
      BL{}
    case True{} True{}:
      BR{}

def bits(+n: Nat, +x: U32, +y: U32) -> Path:
  match n:
    case 0n:
      End{}
    case 1n+p:
      Go{way(bit_at(y, p), bit_at(x, p)), bits(p, x, y)}

# One machine out of the grid, with its labels.
type Held is Type:
  Held{vm: V.VM, labels: Map<&2, U32>}

def join_tl(got: Held & Grid, tr: Grid, bl: Grid, br: Grid) -> Held & Grid:
  (held, tl) = got
  (held, Quad{tl, tr, bl, br})

def join_tr(got: Held & Grid, tl: Grid, bl: Grid, br: Grid) -> Held & Grid:
  (held, tr) = got
  (held, Quad{tl, tr, bl, br})

def join_bl(got: Held & Grid, tl: Grid, tr: Grid, br: Grid) -> Held & Grid:
  (held, bl) = got
  (held, Quad{tl, tr, bl, br})

def join_br(got: Held & Grid, tl: Grid, tr: Grid, bl: Grid) -> Held & Grid:
  (held, br) = got
  (held, Quad{tl, tr, bl, br})

def walk(path: Path, grid: Grid) -> Held & Grid:
  match path grid:
    case End{} Cell{vm, labels}:
      (Held{vm, labels}, spare())
    case End{} Quad{tl, tr, bl, br}:
      gone = discard(Quad{tl, tr, bl, br})
      (Held{idle(), no_labels()}, spare())
    case Go{TL{}, rest} Quad{tl, tr, bl, br}:
      join_tl(walk(rest, tl), tr, bl, br)
    case Go{TR{}, rest} Quad{tl, tr, bl, br}:
      join_tr(walk(rest, tr), tl, bl, br)
    case Go{BL{}, rest} Quad{tl, tr, bl, br}:
      join_bl(walk(rest, bl), tl, tr, br)
    case Go{BR{}, rest} Quad{tl, tr, bl, br}:
      join_br(walk(rest, br), tl, tr, bl)
    case Go{turn, rest} Cell{vm, labels}:
      gone = sink(vm)
      (Held{idle(), no_labels()}, spare())

def put_tl(child: Grid, tr: Grid, bl: Grid, br: Grid) -> Grid:
  Quad{child, tr, bl, br}

def put_tr(tl: Grid, child: Grid, bl: Grid, br: Grid) -> Grid:
  Quad{tl, child, bl, br}

def put_bl(tl: Grid, tr: Grid, child: Grid, br: Grid) -> Grid:
  Quad{tl, tr, child, br}

def put_br(tl: Grid, tr: Grid, bl: Grid, child: Grid) -> Grid:
  Quad{tl, tr, bl, child}

def put(path: Path, grid: Grid, vm: V.VM, labels: Map<&2, U32>) -> Grid:
  match path grid:
    case End{} Cell{old, stale}:
      gone = sink(old)
      Cell{vm, labels}
    case End{} Quad{tl, tr, bl, br}:
      gone = discard(Quad{tl, tr, bl, br})
      Cell{vm, labels}
    case Go{TL{}, rest} Quad{tl, tr, bl, br}:
      put_tl(put(rest, tl, vm, labels), tr, bl, br)
    case Go{TR{}, rest} Quad{tl, tr, bl, br}:
      put_tr(tl, put(rest, tr, vm, labels), bl, br)
    case Go{BL{}, rest} Quad{tl, tr, bl, br}:
      put_bl(tl, tr, put(rest, bl, vm, labels), br)
    case Go{BR{}, rest} Quad{tl, tr, bl, br}:
      put_br(tl, tr, bl, put(rest, br, vm, labels))
    case Go{turn, rest} Cell{old, stale}:
      gone = sink(old)
      Cell{vm, labels}

def stamp(vm: V.VM, +id: U32) -> V.VM:
  V.VM{mem, ds, cs, ip, control, output} = vm
  mem = V.write_cell(mem, 0, id)
  mem = V.write_cell(mem, 96, U32.and(id, 127))
  mem = V.write_cell(mem, 100, U32.shrn(id, 7n))
  V.VM{mem, ds, cs, ip, control, output}

# End text with one newline. Empty text stays empty.
def end_line(text: String) -> String:
  match text:
    case SNil{}:
      ""
    case SCon{Chr{10}, SNil{}}:
      "\n"
    case SCon{c, SNil{}}:
      SCon{c, "\n"}
    case SCon{c, rest}:
      SCon{c, end_line(rest)}

# Take the output out of a machine and leave its buffer empty.
def take_output(vm: V.VM) -> V.VM & String:
  V.VM{mem, ds, cs, ip, control, output} = vm
  (V.VM{mem, ds, cs, ip, control, ""}, end_line(output))

# The report of a line, then what the machine wrote, in the order of I.flush.
def drain_shell(shell: I.Shell) -> I.Shell:
  I.Shell{vm, labels, assembling, quit, report} = shell
  V.pair(V.VM, String, I.Shell, take_output(vm), vm => text => (
    I.Shell{vm, labels, assembling, quit, report ++ text}
  ))

def from_shell(shell: I.Shell, grid: Grid, +x: U32, +y: U32, +uniform: U32, prior: String, pending: String, input: String, lines: List<&2, String>) -> Desk:
  I.Shell{vm, labels, assembling, quit, report} = shell
  Desk{Board{put(bits(7n, x, y), grid, stamp(vm, machine_id(x, y)), labels), x, y, uniform}, assembling, prior ++ report, quit, pending, input, lines}

# The shell gets the quit flag of the desk. After a quit it runs no word and
# gives the flag back.
def command_at(held: Held, grid: Grid, text: String, assembling: Bool, quit: Bool, +x: U32, +y: U32, +uniform: U32, prior: String, pending: String, input: String, lines: List<&2, String>) -> Desk:
  Held{vm, labels} = held
  from_shell(drain_shell(I.line(text, I.Shell{vm, labels, assembling, quit, ""})), grid, x, y, uniform, prior, pending, input, lines)

def command(got: Held & Grid, text: String, assembling: Bool, quit: Bool, +x: U32, +y: U32, +uniform: U32, prior: String, pending: String, input: String, lines: List<&2, String>) -> Desk:
  (held, grid) = got
  command_at(held, grid, text, assembling, quit, x, y, uniform, prior, pending, input, lines)

type Cast is Type:
  Cast{grid: Grid, report: String, quit: Bool}

def kept(on: Bool, report: String) -> String:
  match on:
    case True{}:
      report
    case False{}:
      drop_text(report)

def cast_shell(shell: I.Shell, +id: U32, on: Bool) -> Cast:
  I.Shell{vm, labels, assembling, quit, report} = shell
  Cast{Cell{stamp(vm, id), labels}, kept(on, report), quit}

def cast_cell(vm: V.VM, +text: String, labels: Map<&2, U32>, +id: U32, on: Bool) -> Cast:
  cast_shell(drain_shell(I.line(text, I.Shell{vm, labels, False{}, False{}, ""})), id, on)

def glue(a: Cast, b: Cast, c: Cast, d: Cast) -> Cast:
  Cast{ga, ra, qa} = a
  Cast{gb, rb, qb} = b
  Cast{gc, rc, qc} = c
  Cast{gd, rd, qd} = d
  Cast{Quad{ga, gb, gc, gd}, ra ++ rb ++ rc ++ rd, Bool.or(Bool.or(qa, qb), Bool.or(qc, qd))}

def cast_grid(+d: Nat, +ox: U32, +oy: U32, +sx: U32, +sy: U32, grid: Grid, +text: String) -> Cast:
  match d grid:
    case 0n Cell{vm, labels}:
      cast_cell(vm, text, labels, machine_id(ox, oy), Bool.and(U32.is_eq(ox, sx), U32.is_eq(oy, sy)))
    case 0n Quad{tl, tr, bl, br}:
      gone = discard(Quad{tl, tr, bl, br})
      cast_cell(idle(), text, no_labels(), 0, False{})
    case 1n+p Cell{vm, labels}:
      cast_cell(vm, text, labels, machine_id(ox, oy), Bool.and(U32.is_eq(ox, sx), U32.is_eq(oy, sy)))
    case 1n+p Quad{tl, tr, bl, br}:
      +step = span(p)
      glue(cast_grid(p, ox, oy, sx, sy, tl, text), cast_grid(p, U32.add(ox, step), oy, sx, sy, tr, text), cast_grid(p, ox, U32.add(oy, step), sx, sy, bl, text), cast_grid(p, U32.add(ox, step), U32.add(oy, step), sx, sy, br, text))

def join_words(words: List<&2, String>) -> String:
  match words:
    case Nil{}:
      ""
    case h <> Nil{}:
      h
    case h <> t:
      h ++ " " ++ join_words(t)

def taken(got: Cast, +x: U32, +y: U32, +uniform: U32, prior: String, quit: Bool, pending: String, input: String, lines: List<&2, String>) -> Desk:
  Cast{grid, report, stop} = got
  Desk{Board{grid, x, y, uniform}, False{}, prior ++ report ++ "all 16384\n", Bool.or(quit, stop), pending, input, lines}

def broadcast(text: String, desk: Desk) -> Desk:
  Desk{board, assembling, report, quit, pending, input, lines} = desk
  Board{grid, +x, +y, +uniform} = board
  taken(cast_grid(7n, 0, 0, x, y, grid, text), x, y, uniform, report, quit, pending, input, lines)

def say(desk: Desk, text: String) -> Desk:
  Desk{board, assembling, report, quit, pending, input, lines} = desk
  Desk{board, assembling, report ++ text, quit, pending, input, lines}

# A row is ready when it ends with a newline or fills the 64 columns.
def row_ready(text: String, n: Nat) -> Bool:
  match text n:
    case SNil{} _:
      False{}
    case SCon{c, rest} 0n:
      True{}
    case SCon{Chr{10}, SNil{}} 1n+p:
      True{}
    case SCon{c, rest} 1n+p:
      row_ready(rest, p)

# A running machine writes at most one character in a frame. Its text waits
# in the machine until a row is ready, so a word is not split into rows.
# A machine that does not run has no more text to add.
def ready(control: V.Control, output: String) -> Bool:
  match control:
    case V.Control{V.Ru{}, reason, at}:
      row_ready(output, 63n)
    case V.Control{mode, reason, at}:
      True{}

def take_if(go: Bool, vm: V.VM) -> V.VM & String:
  match go:
    case True{}:
      take_output(vm)
    case False{}:
      (vm, "")

def take_ready(all: Bool, vm: V.VM) -> V.VM & String:
  V.VM{mem, ds, cs, ip, +control, +output} = vm
  take_if(Bool.or(all, ready(control, output)), V.VM{mem, ds, cs, ip, control, output})

def drain_held(all: Bool, held: Held, grid: Grid, +x: U32, +y: U32) -> Grid & String:
  Held{vm, labels} = held
  V.pair(V.VM, String, Grid & String, take_ready(all, vm), vm => text => (
    (put(bits(7n, x, y), grid, vm, labels), text)
  ))

def drain_at(all: Bool, got: Held & Grid, +x: U32, +y: U32) -> Grid & String:
  (held, grid) = got
  drain_held(all, held, grid, x, y)

# Move the output of the marked machine to the report. all also takes a row
# that is not ready: use it before the machine loses the console.
def drain(all: Bool, desk: Desk) -> Desk:
  Desk{board, assembling, report, quit, pending, input, lines} = desk
  Board{grid, +x, +y, uniform} = board
  V.pair(Grid, String, Desk, drain_at(all, walk(bits(7n, x, y), grid), x, y), grid => text => (
    Desk{Board{grid, x, y, uniform}, assembling, report ++ text, quit, pending, input, lines}
  ))

def mark_quit(desk: Desk) -> Desk:
  Desk{board, assembling, report, quit, pending, input, lines} = desk
  Desk{board, assembling, report, True{}, pending, input, lines}

def halt(desk: Desk) -> Desk:
  mark_quit(drain(True{}, desk))

def apply_line(text: String, desk: Desk) -> Desk:
  Desk{board, +assembling, report, quit, pending, input, lines} = desk
  Board{grid, +x, +y, +uniform} = board
  command(walk(bits(7n, x, y), grid), text, assembling, quit, x, y, uniform, report, pending, input, lines)

def with_uniform(+n: U32, desk: Desk) -> Desk:
  Desk{board, assembling, report, quit, pending, input, lines} = desk
  Board{grid, x, y, uniform} = board
  gone = U32.add(uniform, 0)
  Desk{Board{grid, x, y, n}, assembling, report, quit, pending, input, lines}

def arm_go(parsed: Maybe<&2, U32>, desk: Desk) -> Desk:
  match parsed:
    case Some{n}:
      with_uniform(n, desk)
    case None{}:
      say(desk, "usage: /u hex\n")

def arm(word: String, desk: Desk) -> Desk:
  arm_go(T.read_hex(word), desk)

def route(words: List<&2, String>, text: String, desk: Desk) -> Desk:
  match words:
    case "/q" <> Nil{}:
      halt(desk)
    case "/u" <> Nil{}:
      say(desk, "usage: /u hex\n")
    case "/u" <> word <> Nil{}:
      arm(word, desk)
    case "/all" <> Nil{}:
      say(desk, "usage: /all command\n")
    case "/all" <> rest:
      broadcast(join_words(rest), desk)
    case _:
      apply_line(text, desk)

def apply_norm(+text: String, desk: Desk) -> Desk:
  route(String.split(text, ' '), text, desk)

def on_line(text: String, desk: Desk) -> Desk:
  apply_norm(T.normalize(text), desk)

# A quit ends the input: the rest of the chunk does not run.
def pump(chunk: String, desk: Desk) -> Desk:
  match chunk desk:
    case SNil{} desk:
      desk
    case chunk Desk{board, assembling, report, True{}, pending, input, lines}:
      gone = drop_text(chunk)
      Desk{board, assembling, report, True{}, pending, input, lines}
    case SCon{Chr{4}, SNil{}} desk:
      halt(desk)
    case SCon{Chr{10}, tail} Desk{board, assembling, report, quit, pending, input, lines}:
      pump(tail, on_line(String.reverse(pending), Desk{board, assembling, report, quit, "", input, lines}))
    case SCon{c, tail} Desk{board, assembling, report, quit, pending, input, lines}:
      pump(tail, Desk{board, assembling, report, quit, SCon{c, pending}, input, lines})

def keep_board(closed: Bool, board: Board, assembling: Bool, report: String, quit: Bool, pending: String, input: String, lines: List<&2, String>) -> Desk:
  match closed:
    case True{}:
      Board{grid, x, y, uniform} = board
      gone = discard(grid)
      idle_word = uniform
      quiet = drop_text(input)
      rest = drop_lines(lines)
      Desk{Board{spare(), 0, 0, 0}, assembling, report, True{}, pending, "", Nil{}}
    case False{}:
      Desk{board, assembling, report, quit, pending, input, lines}

def flush(empty: Bool, text: String) -> IO(Unit):
  match empty:
    case True{}:
      do IO<Unit>:
        return Unit{}
    case False{}:
      IO.write(text)

def take_lines(n: Nat, lines: List<&2, String>) -> List<&2, String>:
  match n lines:
    case 0n extra:
      gone = drop_lines(extra)
      Nil{}
    case 1n+p Nil{}:
      Nil{}
    case 1n+p h <> t:
      h <> take_lines(p, t)

def keep(lines: List<&2, String>) -> List<&2, String>:
  take_lines(40n, lines)

def finish_line(empty: Bool, acc: String, lines: List<&2, String>) -> List<&2, String>:
  match empty:
    case True{}:
      gone = drop_text(acc)
      lines
    case False{}:
      String.reverse(acc) <> lines

# Walk a report. The first argument shrinks. A full row (64 cells) wraps.
def absorb(text: String, +acc: String, lines: List<&2, String>, n: Nat) -> List<&2, String>:
  match text n:
    case SNil{} _:
      finish_line(String.is_empty(acc), acc, lines)
    case SCon{Chr{10}, rest} _:
      absorb(rest, "", String.reverse(acc) <> lines, 64n)
    case SCon{c, rest} 0n:
      absorb(rest, SCon{c, ""}, String.reverse(acc) <> lines, 63n)
    case SCon{c, rest} 1n+p:
      absorb(rest, SCon{c, acc}, lines, p)

def store(empty: Bool, board: Board, assembling: Bool, report: String, quit: Bool, pending: String, input: String, lines: List<&2, String>) -> Desk:
  match empty:
    case True{}:
      gone = drop_text(report)
      Desk{board, assembling, "", quit, pending, input, lines}
    case False{}:
      Desk{board, assembling, "", quit, pending, input, keep(absorb(report, "", lines, 64n))}

def commit(desk: Desk) -> Desk:
  Desk{board, assembling, +report, quit, pending, input, lines} = desk
  store(String.is_empty(report), board, assembling, report, quit, pending, input, lines)

def is_intro(p: U32) -> Bool:
  match p:
    case 33:
      True{}
    case 43:
      True{}
    case 58:
      True{}
    case 63:
      True{}
    case 64:
      True{}
    case 94:
      True{}
    case 96:
      True{}
    case _:
      False{}

# ?d ?c ?s ?i are queries. Every other one-letter register word is upper case.
def query_letter(c: Char) -> Bool:
  match c:
    case Chr{100}:
      True{}
    case Chr{99}:
      True{}
    case Chr{115}:
      True{}
    case Chr{105}:
      True{}
    case _:
      False{}

def keep_query(hold: Bool, p: U32, c: Char) -> String:
  match hold:
    case True{}:
      SCon{Chr{p}, SCon{c, ""}}
    case False{}:
      SCon{Chr{p}, SCon{Char.to_upper(c), ""}}

def lift_pair(mark: Bool, +p: U32, +c: Char) -> String:
  match mark:
    case False{}:
      SCon{Chr{p}, SCon{c, ""}}
    case True{}:
      keep_query(Bool.and(U32.is_eq(p, 63), query_letter(c)), p, c)

def lift_word(word: String) -> String:
  match word:
    case "/c":
      "/C"
    case SCon{Chr{+p}, SCon{c, SNil{}}}:
      lift_pair(is_intro(p), p, c)
    case _:
      word

def lift_words(words: List<&2, String>) -> List<&2, String>:
  match words:
    case Nil{}:
      Nil{}
    case h <> t:
      lift_word(h) <> lift_words(t)

def lift_line(text: String) -> String:
  join_words(lift_words(String.split(text, ' ')))

def enter(desk: Desk) -> Desk:
  Desk{board, assembling, report, quit, pending, input, lines} = desk
  +shown = lift_line(input)
  on_line(shown, Desk{board, assembling, report, quit, pending, "", keep(("> " ++ shown) <> lines)})

def chop(text: String) -> String:
  match text:
    case SNil{}:
      ""
    case SCon{c, SNil{}}:
      ""
    case SCon{c, rest}:
      SCon{c, chop(rest)}

def backspace(desk: Desk) -> Desk:
  Desk{board, assembling, report, quit, pending, input, lines} = desk
  Desk{board, assembling, report, quit, pending, chop(input), lines}

def room(n: Nat, text: String) -> Bool:
  match n text:
    case 0n extra:
      gone = drop_text(extra)
      False{}
    case 1n+p SNil{}:
      True{}
    case 1n+p SCon{c, rest}:
      room(p, rest)

def printable(+code: U32) -> Bool:
  Bool.and(U32.is_lt(31, code), U32.is_lt(code, 127))

def write_char(ok: Bool, code: U32, desk: Desk) -> Desk:
  match ok:
    case False{}:
      desk
    case True{}:
      Desk{board, assembling, report, quit, pending, input, lines} = desk
      Desk{board, assembling, report, quit, pending, input ++ SCon{Chr{code}, ""}, lines}

def type_char(ok: Bool, +code: U32, desk: Desk) -> Desk:
  match ok:
    case False{}:
      desk
    case True{}:
      Desk{board, assembling, report, quit, pending, +input, lines} = desk
      write_char(room(60n, input), code, Desk{board, assembling, report, quit, pending, input, lines})

def keyed(+code: U32, desk: Desk) -> Desk:
  match code:
    case 13:
      enter(desk)
    case 127:
      backspace(desk)
    case _:
      type_char(printable(code), code, desk)

def typing(down: Bool, +code: U32, desk: Desk) -> Desk:
  match down:
    case False{}:
      desk
    case True{}:
      keyed(code, desk)

def moved(+nx: U32, +ny: U32, desk: Desk) -> Desk:
  Desk{board, assembling, report, quit, pending, input, lines} = desk
  Board{grid, x, y, uniform} = board
  Desk{Board{grid, nx, ny, uniform}, assembling, report ++ "@@ " ++ T.hex_fixed(8n, machine_id(nx, ny), "") ++ "\n", quit, pending, input, lines}

# The old machine gives up its text first. The new id goes through the
# report too, so the console shows them in that order.
def place(stay: Bool, +nx: U32, +ny: U32, desk: Desk) -> Desk:
  match stay:
    case True{}:
      desk
    case False{}:
      moved(nx, ny, drain(True{}, desk))

def retarget(+nx: U32, +ny: U32, desk: Desk) -> Desk:
  Desk{board, assembling, report, quit, pending, input, lines} = desk
  Board{grid, +x, +y, uniform} = board
  place(Bool.and(U32.is_eq(nx, x), U32.is_eq(ny, y)), nx, ny, Desk{Board{grid, x, y, uniform}, assembling, report, quit, pending, input, lines})

def aim(panel: Bool, +px: U32, +py: U32, desk: Desk) -> Desk:
  match panel:
    case False{}:
      desk
    case True{}:
      retarget(U32.shrn(px, 2n), U32.shrn(py, 2n), desk)

def click(down: Bool, +px: U32, +py: U32, desk: Desk) -> Desk:
  match down:
    case False{}:
      desk
    case True{}:
      aim(U32.is_lt(px, 512), px, py, desk)

def close_board(desk: Desk) -> Desk:
  Desk{board, assembling, report, quit, pending, input, lines} = desk
  keep_board(True{}, board, assembling, report, quit, pending, input, lines)

def shut(desk: Desk) -> Desk:
  close_board(drain(True{}, desk))

# A quit ends the events of this frame too.
def fold(events: List<&1, Event>, desk: Desk) -> Desk:
  match events desk:
    case Nil{} desk:
      desk
    case events Desk{board, assembling, report, True{}, pending, input, lines}:
      gone = drop_events(events)
      Desk{board, assembling, report, True{}, pending, input, lines}
    case Close{} <> rest desk:
      gone = drop_events(rest)
      shut(desk)
    case Mouse{+x, +y, button, down} <> rest desk:
      fold(rest, click(down, x, y, desk))
    case Key{+key, down} <> rest desk:
      fold(rest, typing(down, key, desk))
    case other <> rest desk:
      fold(rest, desk)

def prompt(input: String) -> String:
  "> " ++ input ++ SCon{Chr{1}, ""}

def beside(got: Grid & Image, +x: U32, +y: U32, +lines: List<&2, String>, +entry: String) -> Board & Image:
  (grid, tiles) = got
  (Board{grid, x, y, 0}, Qua{tiles, console(9n, 0, 0, lines, entry), Pix{1713186}, Pix{1713186}})

def scene(board: Board, +lines: List<&2, String>, +entry: String) -> Board & Image:
  Board{grid, +x, +y, uniform} = board
  beside(frame(7n, 0, 0, x, y, uniform, grid), x, y, lines, entry)

def hello() -> List<&2, String>:
  "@@ 00000000" <> ("/u hex arms every ti machine. /q quits." <> ("click a square, then type." <> Nil{}))

type Stage is Type:
  Stage{window: Window, board: Board, image: Image, assembling: Bool, report: String, quit: Bool, pending: String, input: String, lines: List<&2, String>}

def staged(got: Board & Image, window: Window, assembling: Bool, report: String, quit: Bool, pending: String, input: String, lines: List<&2, String>) -> Stage:
  (board, image) = got
  Stage{window, board, image, assembling, report, quit, pending, input, lines}

def typed(desk: Desk, window: Window, image: Image) -> Stage:
  Desk{board, assembling, report, quit, pending, input, lines} = desk
  Stage{window, board, image, assembling, report, quit, pending, input, lines}

def next_stage(shown: Window & Image & List<&1, Event>, board: Board, assembling: Bool, report: String, quit: Bool, pending: String, input: String, lines: List<&2, String>, chunk: String) -> Stage:
  (window, image, events) = shown
  gone = Image.drop(image)
  typed(fold(events, pump(chunk, drain(False{}, commit(Desk{board, assembling, report, quit, pending, input, lines})))), window, Pix{0})

def with_view(stage: Stage) -> Stage:
  Stage{window, board, image, assembling, report, quit, pending, +input, +lines} = stage
  dropped = Image.drop(image)
  staged(scene(board, lines, prompt(input)), window, assembling, report, quit, pending, input, lines)

@unsafe def loop(stage: Stage) -> IO(Unit):
  match stage:
    case Stage{window, Board{grid, x, y, uniform}, image, assembling, report, True{}, pending, input, lines}:
      gone = discard(grid)
      dropped = Image.drop(image)
      quiet = drop_text(input)
      rest = drop_lines(lines)
      do IO<Unit>:
        flush(String.is_empty(report), report)
        Window.close(window)
    case Stage{window, board, image, assembling, +report, False{}, pending, input, lines}:
      do IO<Unit>:
        flush(String.is_empty(report), report)
        shown : Window & Image & List<&1, Event> <- Window.frame(window, image)
        chunk : String <- Poll.stdin(256)
        loop(with_view(next_stage(shown, board, assembling, report, False{}, pending, input, lines, chunk)))

def main() -> IO(Unit):
  do IO<Unit>:
    IO.write("b4 machines. the repl is the panel on the right. click a square, then type.\n")
    IO.write("@@ is the machine id. @x is the column and @y is the row. ?a is the color.\n")
    IO.write("/u hex arms every ti machine. high byte 0 runs an opcode, 1 pushes unsigned, 2 pushes signed.\n")
    window : Window <- IO.try(Window, Window.open("b4 machines", 1024, 512))
    loop(staged(scene(Board{grow(7n, 0, 0), 0, 0, 0}, hello(), prompt("")), window, False{}, "", False{}, "", "", hello()))
