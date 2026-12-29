import B4.AsmSyntax
import B4.Theory
import B4.Heap

/-!
# mm: a memory allocator in b4a

The code of `b4a/mm.b4a`, which is tangled from `b4a/mm.b4a.org`, inline. The
two must be the same: `imp/mm-sync-test.sh` compares them. The arena is a list
of blocks, each a 12-byte header - `+0` the next block (`0` at the last), `+4`
the size of its data, `+8` whether it is used (`0` if free) - followed by its
data.

* `mm-init ( a bytes -- )` makes `bytes` bytes at `a` one free block, header
  included: its data is `bytes - 12`. With no room for a header the heap is
  empty.
* `mm-alloc ( n -- a )` rounds `n` up to whole cells, at least one, and takes the
  first free block big enough, splitting off what is left when that is at least
  28 bytes (a header and 16 bytes of data); while it looks, it merges each free
  block it meets with the free blocks after it. It answers the address of the
  data, or `0` if `n` is negative or no block is big enough.
* `mm-free ( a -- )` marks the block free again; `0` is ignored.
* `mm-size ( a -- n )` is the size of the data of a block.
* `mm-count ( -- n )` is the number of blocks in use.

`MM.alloc` is the same algorithm on a list of blocks (`B4.Heap.alloc`, in
bytes: a header of 12, a split at 28), the model the code is meant to follow.
For now they are related only by a random test, `examples/MMTest.lean` (the
machine and the model agree); proving it is still to do.
-/

namespace B4.MM

/-- The allocator, in b4a. -/
def code : Asm.Program := b4a! r#"
:mm-heap $00000000                    # the first block
:mm-n    $00000000                    # the size wanted
:mm-p    $00000000                    # the block in hand

:mm-init                              # ( a bytes -- ) one free block at a
  du lb 0C lt .i                      # no room for a header:
    zp zp c0 !mm-heap rt .t           #   an empty heap
  lb 0C sb                            # ( a size )
  ov !mm-heap
  ov c4 ad wi                         # size(a) := size
  du c0 sw wi                         # next(a) := 0
  c0 sw lb 08 ad wi rt                # used(a) := 0

:mm-merge                             # ( -- ) absorb the free blocks after p
  .w @mm-p ri du .i lb 08 ad ri c0 eq .e .t .d
    @mm-p ri du c4 ad ri lb 0C ad     # ( q size(q)+12 )
    @mm-p c4 ad ri ad                 # ( q size )
    @mm-p c4 ad wi                    # size(p) := size
    ri @mm-p wi                       # next(p) := next(q)
  .o rt

:mm-claim                             # ( -- ) take p, splitting off the rest
  @mm-p c4 ad ri @mm-n sb lb 1C lt nt
  .i
    @mm-p lb 0C ad @mm-n ad           # ( q ) q = p + 12 + n
    @mm-p ri ov wi                    # next(q) := next(p)
    @mm-p c4 ad ri @mm-n sb lb 0C sb  # ( q size(p)-n-12 )
    ov c4 ad wi                       # size(q) := that
    c0 ov lb 08 ad wi                 # used(q) := 0
    @mm-p wi                          # next(p) := q
    @mm-n @mm-p c4 ad wi              # size(p) := n
  .t
  c1 @mm-p lb 08 ad wi rt             # used(p) := 1

:mm-alloc                             # ( n -- a )
  du c0 lt .i zp c0 rt .t             # n < 0: fail
  du c0 eq .i zp c1 .t                # n = 0: one cell
  lb 03 ad ls FC an                   # round n up to whole cells
  du c0 lt .i zp c0 rt .t             # too big to round: fail
  !mm-n
  @mm-heap !mm-p
  .w @mm-p .d
    @mm-p lb 08 ad ri c0 eq
    .i
      mm-merge
      @mm-p c4 ad ri @mm-n lt nt
      .i mm-claim @mm-p lb 0C ad rt .t
    .t
    @mm-p ri !mm-p                    # p := next(p)
  .o
  c0 rt

:mm-free                              # ( a -- )
  du .i c4 sb c0 sw wi rt .t          # used(a - 12) := 0
  zp rt                               # a = 0: nothing to free

:mm-size                              # ( a -- n )
  lb 08 sb ri rt                      # size(a - 12)

:mm-count                             # ( -- n )
  c0 @mm-heap                         # ( n p )
  .w du .d
    du lb 08 ad ri                    # ( n p used(p) )
    dc sw cd ad sw                    # ( n+used(p) p )
    ri                                # p := next(p)
  .o
  zp rt
"#

/-! ### The model -/

/-- A block: the size of its data, in bytes, and whether it is used. -/
abbrev Blk := Heap.Blk

/-- Absorb the free blocks at the front of `bs` into a free block of `size`
(headers of 12 bytes). -/
abbrev absorb (size : Nat) (bs : List Blk) : Nat × List Blk := Heap.absorb 12 size bs

/-- Take a free block of `size` for `n`, splitting off the rest when it is at
least 28 bytes. -/
abbrev claim (n size : Nat) : List Blk := Heap.claim 12 28 n size

/-- **`mm-alloc`, on the blocks**: `Heap.alloc` in bytes, a header of 12 and a
split at 28 — the offset of the block taken from the start of the heap, if one
is big enough, and the blocks after, merged as far as the search went. -/
abbrev alloc (n : Nat) (bs : List Blk) : Option Nat × List Blk := Heap.alloc 12 28 n bs

/-- **`mm-free`, on the blocks**: the block at offset `o` is free. -/
abbrev free (o : Nat) (bs : List Blk) : List Blk := Heap.free 12 o bs

/-- **Bytes are four times cells**: the byte model on blocks four times the size
does what the model in cells (`Heap.alloc 3 7`) does, with offsets four times. -/
theorem alloc_cells (n : Nat) (bs : List Blk) :
    alloc (4 * n) (bs.map (Heap.Blk.scale 4)) =
      ((Heap.alloc 3 7 n bs).1.map (4 * ·), (Heap.alloc 3 7 n bs).2.map (Heap.Blk.scale 4)) :=
  Heap.alloc_scale (k := 4) (by decide) 3 7 n bs

/-- **`mm-init`, on the blocks**: the heap in an arena of `bytes`. -/
abbrev init (bytes : Int) : List Blk := Heap.init 12 bytes

/-- **`mm-count`, on the blocks**. -/
abbrev count (bs : List Blk) : Nat := Heap.count bs

/-- **`mm-size`, on the blocks**: of the block at offset `o`. -/
abbrev size (o : Nat) (bs : List Blk) : Option Nat := Heap.sizeAt 12 o bs

/-- The size `mm-alloc` looks for when asked for `n`: whole cells, at least one.
None if `n` is negative, or too big to round up in 32 bits. -/
def round (n : Int) : Option Nat :=
  if n < 0 then none
  else
    let m := (max n.toNat 1 + 3) / 4 * 4
    if m < 2 ^ 31 then some m else none

/-! ### Reading the heap back -/

/-- The blocks in a machine's memory, from block `a`, at most `fuel` of them. -/
def blocks (s : State) : Nat → Nat → List Blk
  | 0, _ => []
  | fuel + 1, a =>
    if a = 0 then [] else
      ⟨(getVal s.mem (a + 4)).toNat, getVal s.mem (a + 8) != 0⟩ ::
        blocks s fuel (getVal s.mem a).toNat

/-- A machine with the allocator loaded, its stacks empty. -/
def boot : State := setRST (code.load mkInitialState) 1

/-- Call a routine with arguments, and give the stack after. -/
def call (s : State) (name : String) (args : List UInt32) : State × List UInt32 :=
  let s := args.foldl dpush s
  let s := cpush s 0
  let s := setRST (setIP s (code.addr name)) 1
  let s := run s
  (s, dstack s)

/-- Pop the whole data stack. -/
def clear (s : State) : State := (List.range (getDSH s)).foldl (fun s _ => (dpop s).2) s

end B4.MM
