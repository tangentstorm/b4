import B4.MM
open B4 B4.MM

/-! The allocator in b4a against its model, on edge cases and on random
allocations and frees. A `#guard` that fails is an error, so
`lake env lean examples/MMTest.lean` fails. -/

def H : UInt32 := 0x1000

def heap (s : State) : List Blk := blocks s 1000 (getVal s.mem (code.addr "mm-heap")).toNat

/-- A machine with an arena of `bytes` bytes at `H`. -/
def arena (bytes : Int) : State := (call boot "mm-init" [H, fromInt32 bytes]).1

/-- Allocate on the machine (with its stack left empty) and on the model, and say
whether the address, the stack and the blocks agree. -/
def allocBoth (n : Int) (s : State) (m : List Blk) : State × List Blk × UInt32 × Bool :=
  let (s', ds) := call s "mm-alloc" [fromInt32 n]
  let s' := clear s'
  let (o, m') := match round n with
    | some k => alloc k m
    | none => (none, m)
  let a : UInt32 := match o with
    | some o => H + o.toUInt32 + 12
    | none => 0
  (s', m', a, ds == [a] && heap s' == m')

/-- `mm-count` and, for each live block, `mm-size` agree with the model. -/
def queries (s : State) (m : List Blk) (live : List UInt32) : Bool :=
  (call s "mm-count" []).2 == [(count m).toUInt32] && count m == live.length &&
  live.all fun a =>
    (call s "mm-size" [a]).2.map (some ·.toNat) == [size (a - H - 12).toNat m]

/-- Run `k` random operations (from seed `g`) on the machine and on the model;
count the steps where they disagree. -/
def check : Nat → Nat → State → List Blk → List UInt32 → Nat
  | 0, _, _, _, _ => 0
  | k + 1, g, s, m, live =>
    let g := (g * 1103515245 + 12345) % 2147483648
    if g % 3 = 0 && !live.isEmpty then
      let a := live[(g / 3) % live.length]!
      let (s', ds) := call s "mm-free" [a]
      let m' := free (a - H - 12).toNat m
      let live := live.erase a
      (if ds == [] && heap s' == m' && queries s' m' live then 0 else 1) + check k g s' m' live
    else
      let n : Int := (g / 7) % 200 - 5
      let (s', m', a, ok) := allocBoth n s m
      let live := if a == 0 then live else live ++ [a]
      (if ok && queries s' m' live then 0 else 1) + check k g s' m' live

-- 0 disagreements in 1000 random operations
#guard check 1000 42 (arena 4000) (init 4000) [] == 0

-- mm-init: the header is part of the arena, and an arena without room for one is
-- empty and not written
#guard heap (arena 0x100) == [⟨0xF4, false⟩]
#guard [(-0x80000000 : Int), -1, 0, 11, 12, 13, 16, 4000].all fun b =>
  heap (arena b) == init b && dstack (arena b) == []
#guard (arena 11).mem.extract 0x1000 0x1010 == boot.mem.extract 0x1000 0x1010

-- mm-alloc: every size around the limits, in an arena with 40 usable bytes
#guard [(-0x80000000 : Int), -4, -3, -1, 0, 1, 4, 5, 12, 13, 16, 36, 37, 40, 41,
    0x7FFFFFFC, 0x7FFFFFFD, 0x7FFFFFFF].all fun n =>
  (allocBoth n (arena 52) (init 52)).2.2.2

-- the split: 28 bytes left are split off, 24 are not
#guard heap (allocBoth 12 (arena 52) (init 52)).1 == [⟨12, true⟩, ⟨16, false⟩]
#guard heap (allocBoth 16 (arena 52) (init 52)).1 == [⟨40, true⟩]

-- mm-free of 0 changes nothing
#guard (call (arena 52) "mm-free" [0]).2 == [] &&
  heap (call (arena 52) "mm-free" [0]).1 == [⟨40, false⟩]
