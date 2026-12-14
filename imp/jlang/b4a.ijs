NB. b4 bootstrap assembler in j: 2 characters for each byte.
NB. The full assembler (labels, registers, macros) is in b4i.ijs.
load 'b4.ijs'
cocurrent 'b4a'
coinsert 'b4'

NB. asm: source text -> list of bytes. Spaces are ignored. Each pair of
NB. characters that remains is an opcode mnemonic or a pair of hex digits.
NB. ('ad' is both, so write 'AD' for the hex number.) '..' is the byte 0.
NB. Other pairs assemble to 0.
HEX =: '0123456789ABCDEF'
a0 =: {{
  if. (<y) e. impl do. 16b80 + ops i. <y
  elseif. *./ y e. HEX do. 16 #. HEX i. y
  else. 0 end. }}
asm =: {{ a0@> _2 <\ y -. ' ' }}

NB. boot: put the bytes at $100, run until 'hl', and give the data stack.
boot =: {{
  create''
  M =: y (16b100 + i. # y) } M
  run''
  D }}

assert 128 150 255 0 -: asm 'ad lb FF ..'
assert (, 2) -: boot asm 'lb 01 du ad hl'
assert (, 3) -: boot asm 'lb 01 du du ad ad hl'
assert (, 4) -: boot asm 'lb 01 du ad du ad hl'
