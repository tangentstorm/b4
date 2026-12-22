# Checks for the window host in board.bend. They need no window.
# Each line of the output is "ok NAME" or "FAIL NAME: got ... want ...".
import Base
import ./vm.bend as V
import ./b4i.bend as I
import ./board.bend as B

# A small board. Machines (0,0), (1,0), (0,1) and (1,1) are real cells.
# One idle machine fills each other quadrant.
def small(+d: Nat) -> B.Grid:
  match d:
    case 0n:
      B.Cell{B.fresh(0, 0), B.no_labels()}
    case 1n:
      B.grow(1n, 0, 0)
    case 1n+p:
      B.Quad{small(p), B.spare(), B.spare(), B.spare()}

def desk() -> B.Desk:
  B.Desk{B.Board{small(7n), 0, 0, 0}, False{}, "", False{}, "", "", Nil{}}

def reported(desk: B.Desk) -> String:
  B.Desk{board, assembling, report, quit, pending, input, lines} = desk
  report

def shown(lines: List<&2, String>) -> String:
  match lines:
    case Nil{}:
      ""
    case h <> t:
      shown(t) ++ h ++ "|"

# The console rows, oldest first, after the report goes to the panel.
def rows(desk: B.Desk) -> String:
  B.Desk{board, assembling, report, quit, pending, input, lines} = desk
  shown(lines)

def panel(desk: B.Desk) -> String:
  rows(B.commit(desk))

def reboard(got: B.Grid & Image, +x: U32, +y: U32) -> B.Board & Image:
  (grid, image) = got
  (B.Board{grid, x, y, 0}, image)

def view(board: B.Board) -> B.Board & Image:
  B.Board{grid, +x, +y, uniform} = board
  reboard(B.frame(7n, 0, 0, x, y, uniform, grid), x, y)

def framed(got: B.Board & Image, assembling: Bool, report: String, quit: Bool, pending: String, input: String, lines: List<&2, String>) -> B.Desk:
  (board, image) = got
  gone = Image.drop(image)
  B.drain(False{}, B.Desk{board, assembling, report, quit, pending, input, lines})

# What the loop does with the machines in n frames. The image is dropped.
def frames(n: Nat, desk: B.Desk) -> B.Desk:
  match n:
    case 0n:
      desk
    case 1n+p:
      B.Desk{board, assembling, report, quit, pending, input, lines} = desk
      frames(p, framed(view(board), assembling, report, quit, pending, input, lines))

def held(grid: B.Grid) -> String:
  match grid:
    case B.Cell{V.VM{mem, ds, cs, ip, control, output}, labels}:
      output
    case B.Quad{tl, tr, bl, br}:
      held(tl) ++ held(tr) ++ held(bl) ++ held(br)

# All the output that still waits in the machines.
def waiting(desk: B.Desk) -> String:
  B.Desk{B.Board{grid, x, y, uniform}, assembling, report, quit, pending, input, lines} = desk
  held(grid)

def run(text: String, desk: B.Desk) -> B.Desk:
  B.on_line(text, desk)

def started(vm: V.VM, addr: U32) -> V.VM:
  V.VM{mem, ds, cs, ip, control, output} = vm
  V.VM{mem, ds, cs, addr, V.Control{V.Ru{}, V.Clear{}, 0}, output}

def go_at(held: B.Held, grid: B.Grid, +ip: U32, +x: U32, +y: U32) -> B.Grid:
  B.Held{vm, labels} = held
  B.put(B.bits(7n, x, y), grid, started(vm, ip), labels)

# Start the marked machine at an address without a million steps first.
def go(desk: B.Desk, +ip: U32) -> B.Desk:
  B.Desk{B.Board{grid, +x, +y, uniform}, assembling, report, quit, pending, input, lines} = desk
  V.pair(B.Held, B.Grid, B.Desk, B.walk(B.bits(7n, x, y), grid), held => grid => (
    B.Desk{B.Board{go_at(held, grid, ip, x, y), x, y, uniform}, assembling, report, quit, pending, input, lines}
  ))

# The marked machine has one more definition, so the same /all line puts
# "two" at 302 there and at 300 in the others. The report is empty.
def mixed() -> B.Desk:
  B.commit(run("/all two", run("/all :two c2 rt", run(":one c1 rt", desk()))))

def quitting(desk: B.Desk) -> String:
  B.Desk{board, assembling, report, quit, pending, input, lines} = desk
  Bool.pick(String, quit, "quit ", "open ") ++ report

# Key events for a line that the user types in the window, then Enter.
def keys(text: String) -> List<&1, Event>:
  match text:
    case SNil{}:
      Key{13, True{}} <> Nil{}
    case SCon{Chr{c}, rest}:
      Key{c, True{}} <> keys(rest)

def more(a: List<&1, Event>, b: List<&1, Event>) -> List<&1, Event>:
  match a:
    case Nil{}:
      b
    case h <> t:
      h <> more(t, b)

def verdict(same: Bool, name: String, got: String, want: String) -> String:
  match same:
    case True{}:
      "ok " ++ name ++ "\n"
    case False{}:
      "FAIL " ++ name ++ ": got [" ++ got ++ "] want [" ++ want ++ "]\n"

def check(name: String, +got: String, +want: String) -> IO(Unit):
  IO.write(verdict(String.eq(got, want), name, got, want))

# lb 'A' lb 'e' io hop-to-start: writes A for ever, one step in a frame.
def writer() -> String:
  ":300 lb 41 lb 65 io hp FB"

# Writes H, i and a newline, then stops.
def greeter() -> String:
  ":300 lb 48 lb 65 io lb 69 lb 65 io lb 0A lb 65 io hl"

def shell_report(shell: I.Shell) -> String:
  I.Shell{vm, labels, assembling, quit, report} = shell
  report

def vm_line(vm: V.VM, text: String) -> String:
  shell_report(I.line(text, I.Shell{vm, Map.new(&2, U32), False{}, False{}, ""}))

def main() -> IO(Unit):
  do IO<Unit>:
    # Finding 1: the assembly pointer.
    check("fresh machine has @_", vm_line(B.fresh(3, 2), "?_"), "00000300\n")
    check("idle machine has @_", vm_line(B.idle(), "?_"), "00000300\n")
    check("cleared machine has @_", reported(run("?_", run("/C", desk()))), "00000100\n")
    check("define and invoke ^Z", reported(run("?d", run("^Z", run(":Z c1 rt", desk())))), "ds: [1]\n")
    check("the code is at @Z", reported(run("?Z", run(":Z c1 rt", desk()))), "00000300\n")
    check("a definition keeps the pixel program", reported(run("?100", run(":Z c1 rt", desk()))), reported(run("?100", desk())))
    check("a label definition", reported(run("?d", run("two", run(":two c2 rt", desk())))), "ds: [2]\n")
    check("/all defines on each machine", reported(run("?d", B.retarget(1, 1, run("/all ^Z", run("/all :Z c1 rt", desk()))))), "all 16384\nall 16384\n@@ 00000081\nds: [1]\n")
    # Labels: each machine has its own map.
    check("/all label at different addresses, marked", reported(run("?d", mixed())), "ds: [2]\n")
    check("/all label at different addresses, other", reported(run("?d", B.retarget(1, 0, mixed()))), "@@ 00000001\nds: [2]\n")
    check("a label at different addresses, new mark", reported(run("?d", run("two", B.retarget(1, 1, mixed())))), "@@ 00000081\nds: [2 2]\n")
    check("a label stays with its machine", reported(run("one", B.retarget(1, 0, run(":one c1 rt", desk())))), "@@ 00000001\nunknown token: one\n")
    check("a label is there after the mark comes back", reported(run("?d", run("one", B.retarget(0, 0, B.retarget(1, 0, run(":one c1 rt", desk())))))), "@@ 00000001\n@@ 00000000\nds: [1]\n")
    check("frames and drains keep labels", reported(run("?d", run("one", frames(2n, run(":one c1 rt", desk()))))), "ds: [1]\n")
    check("/C clears one map only", reported(run("?d", run("two", B.retarget(1, 0, run("two", run("/C", mixed())))))), "unknown token: two\n@@ 00000001\nds: [2 2]\n")
    check("/all uses a label that only one machine has", reported(run("?d", B.retarget(1, 0, run("/all one", run(":one c1 rt", desk()))))), "all 16384\n@@ 00000001\nds: []\n")
    # Finding 2: the output.
    check("io reaches the report", reported(run("41 65 io", desk())), "A\n")
    check("io reaches the panel", panel(run("41 65 io", desk())), "A|")
    check("io leaves no output", waiting(run("41 65 io", desk())), "")
    check("the next line does not repeat it", reported(run("42 65 io", run("41 65 io", desk()))), "A\nB\n")
    check("report first, then output", reported(run("41 65 io ?d", desk())), "ds: []\nA\n")
    check("output with its own newline", reported(run("^Z", run(":Z lb 48 lb 65 io lb 0A lb 65 io rt", desk()))), "H\n")
    check("an unknown device writes nothing", reported(run("?s", run("41 1 io", desk()))), "state: na unsupported-device at 16B\n")
    check("/all shows the marked machine only", reported(run("/all 41 65 io", desk())), "A\nall 16384\n")
    check("/all leaves no output", waiting(run("/all 41 65 io", desk())), "")
    check("/u io reaches the report", reported(frames(1n, B.with_uniform(253, run("/all 41 65", desk())))), "all 16384\nA\n")
    check("/u io leaves no output", waiting(frames(1n, B.with_uniform(253, run("/all 41 65", desk())))), "")
    check("a word stays on one row", panel(frames(12n, go(run(greeter(), desk()), 768))), "Hi|")
    check("a full row comes out", reported(frames(256n, go(run(writer(), desk()), 768))), String.repeat("A", 64n) ++ "\n")
    check("a part of a row waits", reported(frames(8n, go(run(writer(), desk()), 768))), "")
    check("a new mark takes the old text first", panel(B.retarget(1, 0, frames(8n, go(run(writer(), desk()), 768)))), "AA|@@ 00000001|")
    check("the same mark changes nothing", waiting(B.retarget(0, 0, frames(8n, go(run(writer(), desk()), 768)))), "AA")
    check("a machine with no mark drops its text", waiting(frames(40n, B.retarget(1, 0, go(run(writer(), desk()), 768)))), "")
    check("/q takes the last text", reported(run("/q", frames(8n, go(run(writer(), desk()), 768)))), "AA\n")
    check("close takes the last text", reported(B.shut(frames(8n, go(run(writer(), desk()), 768)))), "AA\n")
    check("end of input takes the last text", reported(B.pump(SCon{Chr{4}, ""}, frames(8n, go(run(writer(), desk()), 768)))), "AA\n")
    # Quit: no input runs after it.
    check("stdin stops after /q", quitting(B.pump("/q\n?d\n", desk())), "quit ")
    check("stdin runs the lines before /q", quitting(B.pump("?d\n/q\n?i\n", desk())), "quit ds: []\n")
    check("stdin stops after a quit inside a line", quitting(B.pump("?d /q\n?d\n", desk())), "quit ds: []\n")
    check("stdin stops after /all /q", quitting(B.pump("/all /q\n?d\n", desk())), "quit all 16384\n")
    check("stdin runs no /all or /u after /q", quitting(B.pump("/q\n/all 41 65 io\n/u\n", desk())), "quit ")
    check("keys stop after /q", quitting(B.fold(more(keys("/q"), keys("?d")), desk())), "quit ")
    check("keys do not run after /q on stdin", quitting(B.fold(keys("?d"), B.pump("/q\n", desk()))), "quit ")
    check("a line keeps the quit flag", quitting(run("?d", run("/q", desk()))), "quit ")
    check("close after /q still quits", quitting(B.fold(more(keys("/q"), Close{} <> Nil{}), desk())), "quit ")
    check("no quit without /q", quitting(B.fold(keys("?d"), B.pump("?d\n", desk()))), "open ds: []\nds: []\n")
    IO.write("all checks ran\n")
