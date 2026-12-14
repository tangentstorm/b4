NB. b4 virtual machine
NB. The Pascal implementation (imp/pas/ub4.pas) is the reference.
NB. The opcode table is in doc/opcodes.org.
cocurrent 'b4'

MSZ =: 65536                    NB. memory size, in bytes
STK =: 256                      NB. cells in each stack
RGO =: 28                       NB. ^\ : address of 'main'
RLP =: 30                       NB. ^^ : list pointer ('last')
RHP =: 31                       NB. ^_ : heap pointer ('here')

create =: {{
  M =: MSZ$0                    NB. memory. one integer for each byte
  D =: 0$0                      NB. data stack
  C =: 0$0                      NB. control stack
  P =: 16b100                   NB. instruction pointer
  ST =: 0                       NB. state flag: 1 while the vm runs
  DB =: 0                       NB. debug flag: 1 after the 'db' op
  O =: ''                       NB. output buffer
  16b100 rset RHP
  0 0$0 }}

NB. 32-bit helpers
u32 =: 4294967296 | ]                         NB. unsigned view
s32 =: _2147483648 + 4294967296 | 2147483648 + ]  NB. signed view
s8  =: _128 + 256 | 128 + ]                   NB. signed byte

NB. echo: write a line to stdout. the echo of J cuts long lines.
echo =: {{ 0 0 $ (y , LF) 1!:2 [ 4 }}

fail =: {{
  echo y
  throw. }}

NB. memory. a read outside the memory gives 0. a write there does nothing.
inm  =: {{ (y >: 0) *. y < MSZ }}
bget =: {{ if. inm y do. y { M else. 0 end. }}
bset =: {{ if. inm y do. M =: (256 | x) y } M end. 0 0$0 }}
mget =: {{ s32 256 #. |. bget"0 y + i.4 }}    NB. fetch i32 (little-endian)
mset =: {{
  (|. (4#256) #: u32 x) bset"0 y + i.4
  0 0$0 }}
rga  =: 4 * ]                                 NB. register address
rget =: mget@rga
rset =: [ mset rga@]

NB. stacks
dput =: {{
  if. STK <: #D do. fail 'overflow(ds)' end.
  D =: D , s32 y
  0 0$0 }}
dpop =: {{
  if. 0 = #D do. fail 'underflow(ds)' end.
  r =. {: D
  D =: }: D
  r }}
dtos =: {{
  if. 1 > #D do. fail 'underflow(tos)' end.
  {: D }}
dnos =: {{
  if. 2 > #D do. fail 'underflow(nos)' end.
  _2 { D }}
cput =: {{
  if. STK <: #C do. fail 'overflow(cs)' end.
  C =: C , s32 y
  0 0$0 }}
cpop =: {{
  if. 0 = #C do. fail 'underflow(cs)' end.
  r =. {: C
  C =: }: C
  r }}
ctos =: {{
  if. 1 > #C do. fail 'underflow(toc)' end.
  {: C }}

NB. control flow helpers. every op is followed by P+1, so 'go' stops
NB. one byte before the target. code cannot run below address $100.
go  =: {{ P =: _1 + y >. 16b100 }}
hop =: {{ go P + s8 bget P + 1 }}

NB. 32-bit floats. a cell holds the bits of an ieee single.
f32 =: {{ {. _1 (3!:5) 2 (3!:4) , y }}        NB. cell -> float
NAN =: _4194304                               NB. $FFC00000
i32 =: {{                                     NB. float -> cell
  if. 128!:5 y do. NAN else. {. _2 (3!:4) 1 (3!:5) , y end. }}
fop =: {{
  t =. f32 dpop y
  a =. f32 dpop y
  dput (i32@u :: (NAN"_)) a , t }}

NB. instruction set
NB. ---------------------------------------------------------------------
NB. math ops
ad =: {{ dput (dpop'') + dpop'' }}
sb =: {{
  t =. dpop''
  dput (dpop'') - t }}
ml =: {{ dput (dpop'') * dpop'' }}
quo =: {{ if. y = 0 do. 0 else. (* x) * (* y) * <. (| x) % | y end. }}
dv =: {{
  t =. dpop''
  dput (dpop'') quo t }}
md =: {{
  t =. dpop''
  a =. dpop''
  dput a - t * a quo t }}
sh =: {{                        NB. shift left. shift right if tos is negative
  t =. dpop''
  t =. (* t) * 32 | | t         NB. the cpu uses 5 bits of the count
  dput t (33 b.) u32 dpop'' }}

NB. logic ops
an =: {{ dput (dpop'') (17 b.) dpop'' }}
or =: {{ dput (dpop'') (23 b.) dpop'' }}
xr =: {{ dput (dpop'') (22 b.) dpop'' }}
nt =: {{ dput _1 - dpop'' }}

NB. comparison ops
eq =: {{ dput - (dpop'') = dpop'' }}
lt =: {{
  t =. dpop''
  dput - (dpop'') < t }}

NB. stack ops
du =: {{ dput dtos'' }}
sw =: {{
  a =. dpop''
  b =. dpop''
  dput a
  dput b }}
ov =: {{ dput dnos'' }}
zp =: {{ 0 0 $ dpop'' }}
dc =: {{ cput dpop'' }}
cd =: {{ dput cpop'' }}

NB. memory ops
rb =: {{ dput bget dpop'' }}
ri =: {{ dput mget dpop'' }}
rs =: {{ dput s8 bget dpop'' }}
wb =: {{
  a =. dpop''
  (dpop'') bset a }}
wi =: {{
  a =. dpop''
  (dpop'') mset a }}

NB. literal ops
lb =: {{
  dput bget P + 1
  P =: P + 1 }}
li =: {{
  dput mget P + 1
  P =: P + 4 }}
ls =: {{
  dput s8 bget P + 1
  P =: P + 1 }}

NB. control flow ops
jm =: {{ go mget P + 1 }}
hp =: hop
h0 =: {{ if. 0 = dpop'' do. hop'' else. P =: P + 1 end. }}
cl =: {{
  cput P + 5
  go mget P + 1 }}
rt =: {{
  P =: _1 + cpop''
  if. P = _1 do. ST =: 0 end. }}
nx =: {{
  if. 0 < ctos'' do. C =: (}: C) , <: {: C end.
  if. 0 = ctos'' do.
    cpop''
    P =: P + 1
  else. hop'' end. }}

NB. float ops
fa =: + / fop
fs =: - / fop
NB. in J, 0*_ and 0%0 are 0. in ieee arithmetic, they are not a number.
fm =: {{ if. (0 e. y) *. _ e. | y do. _. else. * / y end. }} fop
fd =: {{ if. 0 0 -: y do. _. else. % / y end. }} fop
fl =: {{
  t =. f32 dpop''
  dput - (f32 dpop'') (< !. 0) t }}
fi =: {{ dput i32 dpop'' }}

NB. constant ops
c0 =: {{ dput 0 }}
c1 =: {{ dput 1 }}
c2 =: {{ dput 2 }}
n1 =: {{ dput _1 }}
c4 =: {{ dput 4 }}

NB. system ops
io =: {{
  select. a. {~ 256 | dpop''
  case. 'e' do. O =: O , a. {~ 32 >. 256 | dpop''   NB. emit to the buffer
  case. 'o' do. (a. {~ 256 | dpop'') 1!:2 [ 4       NB. write to stdout
  end.
  0 0$0 }}
db =: {{ DB =: 1 }}
hl =: {{ ST =: 0 }}

NB. register ops
er =: {{                        NB. ^R : call the address in R
  cput P + 1
  go rget y }}
rr =: {{ dput rget y }}                       NB. @R : read
wr =: {{ (dpop'') rset y }}                   NB. !R : write
ir =: {{                                      NB. +R : read, then add tos
  a =. rget y
  (a + dpop'') rset y
  dput a }}

NB. opcode table: the names of ops $80..$FF. '' is a free opcode.
ops =: ;: 'ad sb ml dv md sh an or xr nt eq lt du sw ov zp'
ops =: ops , ;: 'dc cd rb ri wb wi lb li rs ls jm hp h0 cl rt nx'
ops =: ops , ;: 'fa fs fm fd fl fi'
ops =: (62 {. ops) , (<'tm') , a:             NB. $BE is tm
ops =: (118 {. ops , ;: 'c0 c1') , ;: 'c2 n1 c4 F9 FA FB FC io db hl'
assert 128 = # ops
impl =: ops -. a: , ;: 'tm F9 FA FB FC'       NB. ops with a definition here

NB. cpu emulator
NB. ---------------------------------------------------------------------
runop =: {{
  if. y = 0 do.
  elseif. y < 16b20 do. er y
  elseif. y < 16b40 do. rr 32 | y
  elseif. y < 16b60 do. wr 32 | y
  elseif. y < 16b80 do. ir 32 | y
  elseif. impl e.~ op =. ops {~ y - 16b80 do. op `:0 ''
  end.
  0 0$0 }}

NB. step: run the instruction at P, then advance P.
step =: {{
  runop bget P
  P =: P + 1
  0 0$0 }}

NB. run: step until 'hl' (or the last 'rt') or 'db'.
run =: {{
  ST =: 1
  DB =: 0
  while. ST *. -. DB do. step'' end.
  0 0$0 }}

NB. call: run the code at address y, then come back.
call =: {{
  cput P
  cput 0
  go y + 1
  run''
  if. -. DB do. P =: cpop'' end.
  0 0$0 }}
