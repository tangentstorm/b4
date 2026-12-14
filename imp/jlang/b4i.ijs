#!/usr/bin/env j
NB. b4i: interactive assembler and debugger for the b4 vm.
NB. The Pascal implementation (imp/pas/ub4i.pas, ub4asm.pas) is the reference.
load 'b4.ijs'

b4hMode =: {. 0 ,~ ". :: 0: 'b4hMode'

cocurrent 'b4i'
coinsert 'b4'
b4hMode =: b4hMode_base_

ord =: a.&i.
HEX =: '0123456789ABCDEF'
REGS =: '@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\]^_'
isHex =: {{ (0 < # y) *. *./ y e. HEX }}      NB. upper case hex number?
unhex =: {{ 16 #. HEX i. y }}
isNum =: {{ isHex }.^:('-' = {.) y }}          NB. hex number with an optional '-'?
ihx =: {{ if. '-' = {. y do. - unhex }. y else. unhex y end. }}
isReg =: {{ (1 = # y) *. ({. y) e. REGS }}    NB. one register character?
regn =: {{ REGS i. {. y }}                    NB. register number
hexstr =: {{ if. y < 0 do. '-' , toupper hfd - y else. toupper hfd y end. }}
hex8 =: {{ toupper _8 {. '00000000' , hfd u32 y }}
hexbyte =: {{ toupper _2 {. '00' , hfd 256 | y }}
stackstr =: {{ x , '[' , (' ' joinstring hexstr&.> <"0 y) , ']' }}

err =: {{
  echo y
  throw. }}

NB. dictionary: labels and their addresses
cleardict =: {{
  names =: 0 $ a:
  addrs =: 0 $ 0
  0 0$0 }}
found =: {{ (<y) e. names }}
find =: {{ addrs {~ names i: <y }}            NB. the newest definition wins
define =: {{
  names =: names , <y
  addrs =: addrs , rget RHP
  if. y -: 'main' do. (rget RHP) rset RGO end.
  0 0$0 }}

NB. assembler
NB. ---------------------------------------------------------------------
NB. opcode: the byte for an op name, or _1.
opcode =: {{
  if. y -: '..' do. 0 return. end.
  if. (2 = # y) *. ({. y) e. '^@!+' do.
    if. isReg }. y do. (regn }. y) + 32 * '^@!+' i. {. y return. end.
  end.
  if. (<y) e. impl , ;: 'tm' do. 16b80 + ops i. <y else. _1 end. }}

emit =: {{                      NB. write a byte at 'here'
  h =. rget RHP
  y bset h
  (h + 1) rset RHP }}
emitv =: {{                     NB. write an i32 at 'here'
  h =. rget RHP
  y mset h
  (h + 4) rset RHP }}
addrOf =: {{                    NB. the address of a label or a register
  if. found y do. find y
  elseif. isReg y do. rga regn y
  else. err 'unknown word:' , y end. }}

NB. regOrVar: 'x regOrVar tok' assembles @R !R (register op), or the
NB. macro for @label !label. x is the base opcode and the memory op.
regOrVar =: {{
  'base op' =. x
  if. isReg y do. emit base + regn y
  else.
    emit opcode 'li'
    emitv addrOf y
    emit opcode op
  end. }}

asmtok =: {{                    NB. assemble one token
  c =. {. y
  r =. }. y
  if. isNum y do. emit ihx y
  elseif. '$' = c do.
    if. isHex r do. emitv unhex r else. err 'bad number: ' , y end.
  elseif. '''' = c do.
    if. 1 < # r do. err 'bad char: ' , r end.
    emit ord {. r , ' '
  elseif. '`' = c do. emitv addrOf r
  elseif. '^' = c do.
    if. isReg r do. emit regn r else. err 'bad word: ' , y end.
  elseif. '@' = c do. (16b20 ; 'ri') regOrVar r
  elseif. '!' = c do. (16b40 ; 'wi') regOrVar r
  elseif. '+' = c do.
    if. isReg r do. emit 16b60 + regn r else. err 'no such word: ' , y end.
  elseif. 0 <: op =. opcode y do. emit op
  else.
    a =. addrOf y
    emit opcode 'cl'
    emitv a
  end.
  0 0$0 }}

NB. colon: the text after ':' sets where the assembler writes.
NB.   :R    point register R at 'here'
NB.   :100  set 'here' to a hex address
NB.   :+10  add a hex number to 'here'
NB.   :name define a label at 'here'
NB.   :     continue at 'here'
colon =: {{
  if. 0 = # y do.
  elseif. isReg y do. (rget RHP) rset regn y
  elseif. isHex y do. (unhex y) rset RHP
  elseif. ('+' = {. y) *. isHex }. y do. ((rget RHP) + unhex }. y) rset RHP
  else. define y end.
  0 0$0 }}

NB. debugger output
NB. ---------------------------------------------------------------------
dis =: {{                       NB. disassemble one byte
  if. y = 0 do. '..'
  elseif. y < 16b80 do. ('^@!+' {~ <. y % 32) , REGS {~ 32 | y
  elseif. 0 < # nm =. > ops {~ y - 16b80 do. nm
  else. hexbyte y end. }}
memstr =: {{ ; (' ' ,~ dis)&.> <"0 bget"0 y + i.16 }}
hexmemstr =: {{ ' ' joinstring hexbyte&.> <"0 bget"0 y + i.16 }}
showregs =: {{
  for_row. _4 ]\ i.32 do.
    echo ; {{ '  ' , (y { REGS) , ': ' , hex8 rget y }}&.> <"0 row
  end.
  0 0$0 }}
drainouthex =: {{
  echo hexbyte # O
  bytes =. hexbyte&.> <"0 ord O
  while. # bytes do.
    echo ' ' joinstring 16 {. bytes
    bytes =. 16 }. bytes
  end.
  O =: ''
  0 0$0 }}

query =: {{                     NB. the text after '?'
  if. (1 = # y) *. (toupper {. y) e. REGS do. echo hex8 rget regn toupper y
  elseif. (2 = # y) *. ('@' = {. y) *. isReg toupper }. y do.
    a =. rget regn toupper }. y
    echo (hex8 a) , ' ' , memstr a
  elseif. ('x' = {: y) *. isHex }: y do. echo hexmemstr unhex }: y
  elseif. isHex y do. echo memstr unhex y
  elseif. found y do. echo (hex8 find y) , ' ' , memstr find y
  else. echo 'invalid address: ' , y end.
  0 0$0 }}

NB. interpreter
NB. ---------------------------------------------------------------------
clear =: {{
  create''
  cleardict'' }}
resetvm =: {{
  D =: 0$0
  C =: 0$0
  P =: 16b100
  0 0$0 }}

NB. calcref: `x @x !x in calculator mode. x is a register or a label.
calcref =: {{
  c =. {. y
  r =. }. y
  if. isReg r do. a =. rga regn r
  elseif. found r do. a =. find r
  else. err 'unknown ' , c , 'word' end.
  select. c
  case. '`' do. dput a
  case. '@' do. dput mget a
  case. '!' do. (dpop'') mset a
  end.
  0 0$0 }}

imm =: {{                       NB. run one token in calculator mode
  select. y
  case. '/C' do. clear''
  case. '/g' ; '//' do. run''
  case. '/ox?' do. drainouthex''
  case. '/R' do. resetvm''
  case. ,&.> '/' ; '/s' do. step''
  case. '?d' do. echo 'ds: ' stackstr D
  case. '?c' do. echo 'cs: ' stackstr C
  case. '?i' do. echo 'ip: ' , hexstr P
  case. '?r' do. showregs''
  case. do.
    c =. {. y
    r =. }. y
    if. '''' = c do. dput ord {. r , ' '
    elseif. c e. '`@!' do. calcref y
    elseif. '?' = c do. query r
    elseif. ('/' = c) *. isHex r do. P =: unhex r
    elseif. isNum y do. dput ihx y
    elseif. found y do. call find y
    elseif. 0 <: op =. opcode y do.
      if. op < 16b20 do. call rget op else. runop op end.
    else. echo 'what does "' , y , '" mean?' end.
  end.
  0 0$0 }}

NB. tokens: split a line at white space. '#' starts a comment, but not
NB. in the character literal '# (a quote that starts a token, then '#').
tokens =: {{
  sp =. y e. ' ' , TAB , CR , LF
  NB. shift right with ({.~ #), so that an empty line is correct also
  start =. (# y) {. 1 , sp                    NB. 1 where a token can start
  lit =. (# y) {. 0 , ('''' = y) *. start     NB. 1 after a quote that starts a token
  line =. y {.~ (('#' = y) *. -. lit) i. 1
  line =. ' ' (I. line e. TAB , CR , LF) } line
  a: -.~ ' ' splitstring line }}

NB. b4line: interpret one line. the result is 1 after '/q'.
b4line =: {{
  done =. 0
  asm =. 0
  toks =. tokens y
  i =. 0
  while. i < # toks do.
    tok =. > i { toks
    i =. i + 1
    if. asm do.
      if. tok -: , ';' do. asm =. 0
      elseif. ':' = {. tok do. colon }. tok
      else. asmtok tok end.
    elseif. ':' = {. tok do.
      asm =. 1
      colon }. tok
    elseif. tok -: '/q' do. done =. 1
    elseif. tok -: '/j' do.
      if. i < # toks do.
        if. isHex a =. > i { toks do. P =: unhex a end.
        i =. i + 1
      else. echo 'usage: /j <address>' end.
    else. imm tok end.
  end.
  if. (0 < # O) *. -. b4hMode do.
    echo O
    O =: ''
  end.
  done }}

NB. main: read lines from stdin until '/q' or the end of the input.
NB. at the end of the input, jconsole gives the line 2!:55''
readln =: {{ 1!:1 [ 1 }}
main =: {{
  clear''
  while. 1 do.
    line =. readln''
    if. line -: '2!:55''''' do. exit 0 end.
    try.
      if. b4line line do. exit 0 end.
    catcht. exit 1
    catch.
      echo 13!:12''
      exit 1
    end.
  end. }}

NB. 1!:1 reads from the script while the script loads, so run 'main' after.
(9!:29) 1 [ 9!:27 'main_b4i_ 0'
