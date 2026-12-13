{$mode delphi}
unit ub4; { the b4 virtual machine }
interface uses uhw,sysutils,process,classes;

type
  value = longint;
  short = -128..127;
  block = array[0..1023] of byte;
  EB4Exception = class(Exception);

const
  stacksize = 256;
  cellsize = sizeof(value);
  {-- memory layout --}
  maxcell = 16383; // * 4 = 64kb total
  maxbyte = ((maxcell+1) * cellsize)-1;
  { ctrl stack }
  ctrlsize = stacksize;
  maxctrl = maxcell;
  minctrl = maxctrl-ctrlsize;
  { data stack }
  datasize = stacksize;
  maxdata = minctrl-1;
  mindata = maxdata-datasize;
  { io buffer }
  maxbuff = mindata-1;
  minbuff = maxbuff-256;
  { scratch workspace }
  maxheap = maxbuff; { so you can read/write the i/o buffer }
  minheap = 256;
  maxblok = 1023;
type
  address = 0..maxcell;
  opcodes = $80..$BF;
  stack = array[0..stacksize-1] of value;
  pstack = ^stack;
  regs = array[0..63] of value;

type
  TB4Process = record
    proc: TProcess;
    active: boolean;
    outbuf: string;  { buffered child stdout not yet returned by io 'r' }
  end;

var
  mem  : array[0..maxbyte] of byte;
  disk : file of block;
  term : uhw.TB4Device;
  vw   : byte = 4;
  ob   : string = '';
  procs: array[0..15] of TB4Process;


const {-- these are all offsets into the mem array --}
{$MACRO ON}
  {$define creg:=-ord('@')}
  { internal names for non-letter character registers }
  RGO = ord('\') creg; { ^\ is address of 'main' at start }
  RLP = ord('^') creg; { ^^ list pointer }
  RHP = ord('_') creg; { ^_ heap/'here' pointer }
  { potential private registers go from $20 (32) to $3F (63) }
//RMZ = $20; {memory size}
  RIP = $21; {instruction pointer}
//RDA = $22; {ds address}
  RDS = $23; {ds height}
  RDZ = $24; {ds size (max height)}
//RCA = $25; {cs address}
  RCS = $26; {cs height}
//RCZ = $27; {cs size (max height)}
  RST = $28; {state flag}
  RDB = $29; {debug flag}
  RED = $31; {used by the debugger's editor}
  RBP = $32; {internal breakpoint}
//  RTB = $3C; {address of term buffer}
{$TYPEDADDRESS OFF}
  rg: ^regs = @mem[0];
  ds : ^stack = @mem[mindata*cellsize];
  cs : ^stack = @mem[minctrl*cellsize];
{$TYPEDADDRESS ON}
{$MACRO OFF}

  procedure open( path : string );
  procedure boot;
  function step : value;
  procedure runa(adr:address);
  procedure runr(reg:char);
  function rdval(adr:address): value;
  procedure wrval(adr:address; v:value);

  { these internal ops are used in the assembler and/or hardware}
  procedure dput( val : value );
  function dpop:value;
  function tos:value;
  procedure dswp;
  procedure zap(v :value);
  procedure runop(op : byte);
  function rega(ch : char):value;
  function regn(ch : char):byte;
  function b4mat(v : value):string;
  procedure WriteStack(pre : string; s:pstack; count:integer);
  procedure cput( val : value );
  function cpop:value;
  procedure go(addr :integer);


implementation
uses math, ub4ops;

procedure boot;
  var i: integer;
  begin
    fillchar(mem, (maxcell + 1) * cellsize, 0);
    rg[RDS] := 0;
    rg[RCS] := 0;
    rg[RIP] := minheap;
    rg[RHP] := minheap;
    rg[RED] := minheap;
    rg[RBP] := maxcell;
    { initialize process array }
    for i := 0 to 15 do begin
      if procs[i].active then begin
        procs[i].proc.Terminate(0);
        procs[i].proc.Free;
      end;
      procs[i].active := false;
      procs[i].outbuf := '';
    end;
  end;

{ helpers }

procedure zap( v : value );
  begin { discards a value (for turbo pascal) }
  end;

function dis(b:byte):string;
  begin
    case b of
      $00: result := '..';
      $01..$1F: result := '^'+chr(64+b);
      $20..$3F: result := '@'+chr(64+b-$20);
      $40..$5F: result := '!'+chr(64+b-$40);
      $60..$7F: result := '^'+chr(64+b-$60);
      $80..$FF: begin
                  result := ub4ops.optbl[b];
                  if result = '' then result := format('%0.2x', [b])
                end
    end
  end;

procedure fail(msg: string);
  begin
    WriteLn(msg);
    WriteLn('ip: ', rg[RIP],' op: ', dis(mem[rg[RIP]]));
    WriteStack('ds: ', ds, rg^[RDS]); WriteLn;
    WriteStack('cs: ', cs, rg^[RCS]); WriteLn;
    raise EB4Exception.Create(msg);
  end;

procedure todo(op : string);
  begin fail('todo: ' + op);
  end;


{ memory routines }

function rdval(adr:address) : value;
  { read a longint (little-endian) }
  var p : ^value;
  begin
    if (adr+4)>length(mem) then fail('read past mem(rdval)');
    {$TYPEDADDRESS off}
    p := @mem[adr];
    {$TYPEDADDRESS on}
    result := p^;
  end;

procedure wrval(adr: address; v:value);
  var p : ^value;
  begin
    {$TYPEDADDRESS off}
    p := @mem[adr];
    {$TYPEDADDRESS on}
    p^ := v;
  end;

function mget(a:address):value;
  begin result := mem[a]
  end;

function bget(a:address):byte;
  begin result := byte(mem[a])
  end;

procedure mset(a:address; v:value);
  begin mem[a] := v
  end;


{ data stack }

procedure dput( val : value );
  begin
    if rg[RDS] >= datasize then fail('overflow(ds)');
    ds[rg[RDS]] := val;
    inc(rg[RDS]);
  end;

function dpop : value;
  begin
    if rg[RDS] = 0 then fail('underflow(ds)');
    dpop := ds[rg[RDS]-1]; dec(rg[RDS]);
  end;

function tos : value;
  begin
    if rg[RDS] < 1 then fail('underflow(tos)')
    else tos := ds[rg[RDS]-1]
  end;

function nos : value;
  begin
    if rg[RDS] < 2 then fail('underflow(nos)')
    else nos := ds[rg[RDS]-2]
  end;

procedure dswp;
  var a,b : value;
  begin a := dpop; b := dpop; dput(a); dput(b);
  end;

function dpon:value; { pop the nos }
  begin dswp; result:=dpop
  end;


{ return stack }

procedure cput( val : value );
  begin
    if rg[RCS] >= ctrlsize then fail('overflow(cs)');
    cs[rg[RCS]] := val;
    inc(rg[RCS]);
  end;

function cpop : value;
  begin
    if rg[RCS] = 0 then fail('underflow(cs)');
    cpop := cs[rg[RCS]-1]; dec(rg[RCS]);
  end;

function toc : value;
  begin
    if rg[RCS] < 1 then fail('underflow(toc)')
    else toc := cs[rg[RCS]-1]
  end;


{ file routines }

procedure open(path:string);
  begin
    assign(disk, path);
  {$i-}
      reset(disk);
      if ioresult <> 0 then rewrite(disk);
      if ioresult <> 0 then fail('couldn''t open '+ path);
  {$i+}
  end;

procedure blok( n : value );
  begin
    if (n < 0) or (n > maxblok)
      then seek(disk, 0)
      else seek(disk, n);
  end;

procedure load;
  var tmp : block;
  begin
    read(disk, tmp);
    move(tmp, mem[minbuff], 1024);
  end;

function size : word;
  { size of disk, in blocks }
  begin size := filesize(disk)
  end;

function grow : word;
  var i : word;
  begin
    i := size;
    if i + 1 < maxblok then begin inc(i); seek(disk, i) end;
    grow := i;
  end;

procedure save;
  var tmp : block;
  begin
    move(mem[minbuff], tmp, 1024);
    write(disk, tmp);
  end;

function regn(ch:char):byte; begin result := ord(upcase(ch)) - ord('@') end;
function rega(ch : char):value; begin result := 4 * regn(ch) end;

procedure go(addr :integer); inline;
  begin
    rg[RIP] := math.max(addr,$100)-1;
  end;

procedure hop(); inline;
  begin
    go(rg[RIP] + int8(mem[rg[RIP]+1]));
  end;

procedure rb; begin dput(mem[dpop]) end;   { read byte }
procedure rs; begin dput(short(mem[dpop])) end;   { read short }
procedure wb; var t:value; begin t:= dpop; mem[t]:= byte(dpop) end;  { write byte  }
procedure ri; begin dput(rdval(dpop)) end; { read integer }
procedure wi; var t:value; begin t := dpop; wrval(t, dpop) end; { write integer }

function oregn(o:byte):byte; begin result := o mod 32 end;
procedure oper(r:byte); inline; begin cput(rg[RIP]+1); go(rg[r]) end; { eval reg }
procedure oprr(r:byte); inline; begin dput(rg[r]) end; { read register }
procedure opwr(r:byte); inline; begin rg[r] := dpop end; { write register }
procedure opir(r:byte); inline;
  var v:value; begin v:=rg[r]; rg[r]+=dpop; dput(v) end; { read+inc register }

procedure PumpProcOutput(index: integer);
var
  buf: string;
  got: integer;
begin
  while procs[index].proc.Output.NumBytesAvailable > 0 do begin
    SetLength(buf, procs[index].proc.Output.NumBytesAvailable);
    got := procs[index].proc.Output.Read(buf[1], Length(buf));
    if got <= 0 then break;
    SetLength(buf, got);
    procs[index].outbuf := procs[index].outbuf + buf;
  end;
end;

function ProcLineReady(index: integer): boolean;
begin
  PumpProcOutput(index);
  Result := Pos(#10, procs[index].outbuf) > 0;
  if not Result then
    Result := (not procs[index].proc.Running) and (Length(procs[index].outbuf) > 0);
end;

procedure opio;
  var ch: char; cmd: char;
      fname: string; f: file of byte;
      fsize, addr, len, i: integer; b: byte;
  begin
    cmd := chr(dpop);
    case cmd of
      'e' : begin  { emit character to output buffer }
              ch := chr(dpop);
              if ch < ' ' then ch := ' ';
              ob:=ob+ch
            end;
      'o' : begin  { output character directly to stdout: (ch --) }
              ch := chr(dpop);
              write(ch);
              flush(output);
            end;
      'd' : begin  { delete file: (filename-ptr -- ) }
              addr := dpop;
              fname := '';
              i := addr;
              while mem[i] <> 0 do begin
                fname := fname + chr(mem[i]);
                inc(i);
              end;
              if FileExists(fname) then DeleteFile(fname);
            end;
      'x' : begin  { file exists: (filename-ptr -- bool) }
              addr := dpop;
              fname := '';
              i := addr;
              while mem[i] <> 0 do begin
                fname := fname + chr(mem[i]);
                inc(i);
              end;
              if FileExists(fname) then dput(-1) else dput(0);
            end;
      'z' : begin  { file size: (filename-ptr -- size|-1) }
              addr := dpop;
              fname := '';
              i := addr;
              while mem[i] <> 0 do begin
                fname := fname + chr(mem[i]);
                inc(i);
              end;
              if FileExists(fname) then begin
                assign(f, fname); reset(f);
                fsize := FileSize(f);
                close(f);
                dput(fsize);
              end else dput(-1);
            end;
      'm' : begin  { map file to memory: (dest-addr filename-ptr --) }
              addr := dpop;  { filename pointer }
              fname := '';
              i := addr;
              while mem[i] <> 0 do begin
                fname := fname + chr(mem[i]);
                inc(i);
              end;
              addr := dpop;  { destination address }
              if FileExists(fname) then begin
                assign(f, fname); reset(f);
                i := addr;
                while not eof(f) do begin
                  read(f, b);
                  mem[i] := b;
                  inc(i);
                end;
                close(f);
              end;
            end;
      's' : begin  { save memory to file: (src-addr len filename-ptr --) }
              fsize := dpop;  { filename pointer }
              len := dpop;    { length }
              addr := dpop;   { source address }
              fname := '';
              i := fsize;
              while mem[i] <> 0 do begin
                fname := fname + chr(mem[i]);
                inc(i);
              end;
              assign(f, fname); rewrite(f);
              for i := addr to addr + len - 1 do
                write(f, mem[i]);
              close(f);
            end;
      'p' : begin  { spawn process: (cmdline-ptr -- handle|-1) }
              addr := dpop;
              fname := '';  { reuse fname for command line }
              i := addr;
              while mem[i] <> 0 do begin
                fname := fname + chr(mem[i]);
                inc(i);
              end;
              { find free slot }
              i := 0;
              while (i < 16) and procs[i].active do inc(i);
              if i >= 16 then begin
                dput(-1);  { no free slots }
              end else begin
                procs[i].proc := TProcess.Create(nil);
                {$IFDEF WINDOWS}
                procs[i].proc.Executable := 'cmd.exe';
                procs[i].proc.Parameters.Add('/c');
                {$ELSE}
                procs[i].proc.Executable := 'sh';
                procs[i].proc.Parameters.Add('-c');
                {$ENDIF}
                procs[i].proc.Parameters.Add(fname);
                procs[i].proc.Options := [poUsePipes];
                procs[i].outbuf := '';
                procs[i].proc.Execute;
                procs[i].active := true;
                dput(i);  { return handle }
              end;
            end;
      'w' : begin  { write line to process: (line-ptr handle --) }
              i := dpop;  { handle }
              addr := dpop;  { line pointer }
              if (i >= 0) and (i < 16) and procs[i].active then begin
                fname := '';  { reuse fname for line }
                while mem[addr] <> 0 do begin
                  fname := fname + chr(mem[addr]);
                  inc(addr);
                end;
                fname := fname + #10;  { add newline }
                procs[i].proc.Input.Write(fname[1], length(fname));
              end;
            end;
      'l' : begin  { line waiting on process stdout: (handle -- bool) }
              i := dpop;  { handle }
              if (i >= 0) and (i < 16) and procs[i].active then begin
                if ProcLineReady(i) then dput(-1) else dput(0);
              end else begin
                dput(-1);  { invalid handle }
              end;
            end;
      'r' : begin  { read line from process, blocking: (dest-ptr handle -- length|-1) }
              i := dpop;  { handle }
              addr := dpop;  { destination pointer }
              if (i >= 0) and (i < 16) and procs[i].active then begin
                while not ProcLineReady(i) do Sleep(1);
                fsize := Pos(#10, procs[i].outbuf);
                if fsize > 0 then begin
                  fname := Copy(procs[i].outbuf, 1, fsize - 1);
                  if (Length(fname) > 0) and (fname[Length(fname)] = #13) then
                    Delete(fname, Length(fname), 1);
                  Delete(procs[i].outbuf, 1, fsize);
                end else if Length(procs[i].outbuf) > 0 then begin
                  fname := procs[i].outbuf;
                  procs[i].outbuf := '';
                end else begin
                  fname := '';
                end;
                len := Length(fname);
                { i, not the byte b: a line can be longer than 255 characters }
                for i := 1 to len do
                  mem[addr + i - 1] := ord(fname[i]);
                mem[addr + len] := 0;  { null terminate }
                dput(len);
              end else begin
                dput(-1);  { invalid handle }
              end;
            end;
      'k' : begin  { kill/close process: (handle --) }
              i := dpop;
              if (i >= 0) and (i < 16) and procs[i].active then begin
                procs[i].proc.Terminate(0);
                procs[i].proc.Free;
                procs[i].outbuf := '';
                procs[i].active := false;
              end;
            end;
      'i' : begin  { read line from stdin: (dest-ptr maxlen -- actual-len) }
              len := dpop;   { max length }
              addr := dpop;  { destination }
              if eof(input) then begin
                mem[addr] := 0;
                dput(0);
                exit;
              end;
              fname := '';
              readln(fname);  { read line from stdin }
              fsize := length(fname);
              if fsize > len then fsize := len;  { cap at maxlen }
              for i := 0 to fsize - 1 do
                mem[addr + i] := ord(fname[i + 1]);
              mem[addr + fsize] := 0;  { null terminate }
              dput(fsize);  { return actual length }
            end;
      'A' : begin  { get argument count: (-- argc) }
              dput(ParamCount);
            end;
      'a' : begin  { get nth argument: (dest-ptr n --) }
              i := dpop;     { argument index }
              addr := dpop;  { destination }
              if (i >= 0) and (i <= ParamCount) then begin
                fname := ParamStr(i);
                fsize := length(fname);
                if fsize > 255 then fsize := 255;  { cap at 255 }
                mem[addr] := fsize;  { write length byte }
                for len := 1 to fsize do
                  mem[addr + len] := ord(fname[len]);
              end else begin
                mem[addr] := 0;  { empty string }
              end;
            end;
      'E' : begin  { get environment variable: (name-ptr dest-ptr --) }
              addr := dpop;  { destination }
              i := dpop;     { name pointer }
              { read null-terminated name }
              fname := '';
              while mem[i] <> 0 do begin
                fname := fname + chr(mem[i]);
                inc(i);
              end;
              { get environment variable }
              fname := GetEnvironmentVariable(fname);
              fsize := length(fname);
              if fsize > 255 then fsize := 255;  { cap at 255 }
              mem[addr] := fsize;  { write length byte }
              for i := 1 to fsize do
                mem[addr + i] := ord(fname[i]);
            end;
      'S' : begin  { sleep: (milliseconds --) }
              i := dpop;
              if i > 0 then Sleep(i);
            end;
    end
  end;

// write a string from memory
procedure wl(a:address);
  var i,b: byte;
  begin
    b := mem[a];
    write(format('(@%x[%x]"', [a,b]));
    for i := 1 to b do write(chr(mem[a+i]));
    writeln('")');
  end;

function pun_to_value(w: longword): value;
begin
  move(w, result, sizeof(result));
end;

function f32_of(v: value): single;
var rec: record case byte of 0: (i: longword); 1: (s: single); end;
begin
  rec.i := longword(v);
  f32_of := rec.s;
end;

function f32bin(a, b: value; which: byte): value;
var
  ra, rb, rr: record case byte of 0: (i: longword); 1: (s: single); end;
  old: TFPUExceptionMask;
begin
  ra.i := longword(a);
  rb.i := longword(b);
  old := GetExceptionMask;
  SetExceptionMask(old + [exInvalidOp, exDenormalized, exZeroDivide,
    exOverflow, exUnderflow, exPrecision]);
  case which of
    0: rr.s := ra.s + rb.s;
    1: rr.s := ra.s - rb.s;
    2: rr.s := ra.s * rb.s;
    else rr.s := ra.s / rb.s;
  end;
  SetExceptionMask(old);
  f32bin := pun_to_value(rr.i);
end;

function f32lt(a, b: value): boolean;
begin
  f32lt := f32_of(a) < f32_of(b);
end;

function f32from(a: value): value;
var rr: record case byte of 0: (i: longword); 1: (s: single); end;
begin
  rr.s := a;
  f32from := pun_to_value(rr.i);
end;


procedure runop(op : byte);
  var t : value;
  begin
    if op=0 then //ok
    else if op<$20 then {^R} oper(oregn(op))
    else if op<$40 then {@R} oprr(oregn(op))
    else if op<$60 then {!R} opwr(oregn(op))
    else if op<$80 then {+R} opir(oregn(op))
    else case op of
      { Do not reformat this function! mkoptbl.pas uses it! }
      $80 : {ad} dput(dpop  + dpop);
      $81 : {sb} dput(-dpop + dpop);
      $82 : {ml} dput(dpop * dpop);
      $83 : {dv} begin t:=dpop; dput(dpop div t) end;
      $84 : {md} begin t:=dpop; dput(dpop mod t) end;
      $85 : {sh} begin t:=dpop; if t<0 then dput(dpop shr -t) else dput(dpop shl t) end;
      $86 : {an} dput(dpop and dpop);
      $87 : {or} dput(dpop or dpop);
      $88 : {xr} dput(dpop xor dpop);
      $89 : {nt} dput(not dpop);
      $8A : {eq} if dpop =  dpop then dput(-1) else dput(0);
      $8B : {lt} begin t:=dpop; if dpop <  t then dput(-1) else dput(0) end;
      $8C : {du} dput(tos);
      $8D : {sw} dswp;
      $8E : {ov} dput(nos);
      $8F : {zp} zap(dpop);
      $90 : {dc} cput(dpop);
      $91 : {cd} dput(cpop);
      $92 : {rb} rb;
      $93 : {ri} ri;
      $94 : {wb} wb;
      $95 : {wi} wi;
      $96 : {lb} begin dput(bget(rg[RIP]+1)); inc(rg[RIP]) end;
      $97 : {li} begin dput(rdval(rg[RIP]+1)); inc(rg[RIP],4) end;
      $98 : {rs} rs;
      $99 : {ls} begin dput(short(bget(rg[RIP]+1))); inc(rg[RIP]) end;
      $9A : {jm} go(rdval(rg[RIP]+1));
      $9B : {hp} hop;
      $9C : {h0} if dpop = 0 then hop else inc(rg[RIP]);
      $9D : {cl} begin cput(rg[RIP]+5); go(rdval(rg[RIP]+1)) end; { call }
      $9E : {rt} begin
                   rg[RIP]:=cpop-1; { no go() b/c b4i^R cputs 0 but go has min$100 }
                   if rg[RIP]=-1 then rg[RST]:=0 end;
      $9F : {nx} begin if toc > 0 then begin t:=cpop; dec(t); cput(t) end;
                   if toc = 0 then begin zap(cpop); inc(rg[RIP]) end
                   else hop end;
      $A0 : {fa} begin t:=dpop; dput(f32bin(dpop, t, 0)) end;
      $A1 : {fs} begin t:=dpop; dput(f32bin(dpop, t, 1)) end;
      $A2 : {fm} begin t:=dpop; dput(f32bin(dpop, t, 2)) end;
      $A3 : {fd} begin t:=dpop; dput(f32bin(dpop, t, 3)) end;
      $A4 : {fl} begin t:=dpop; if f32lt(dpop, t) then dput(-1) else dput(0) end;
      $A5 : {fi} dput(f32from(dpop));
      $BE : {tm} term.invoke(chr(dpop));
      $C0 : {c0} dput(0);
      $C1 : {c1} dput(1);
      { $C2 .. $F5 are off-limits, since they're valid utf-8 start bytes }
      $F6 : {c2} dput(2);
      $F7 : {n1} dput(-1);
      $F8 : {c4} dput(4);
      $F9 : {F9} ;
      $FA : {FA} ;
      $FB : {FB} ;
      $FC : {FC} ;
      $FD : {io} opio;
      $FE : {db} rg[RDB] := 1;
      $FF : {hl} rg[RST] := 0;
      else { no-op };
    end
  end;

function step : value;
  { execute next instruction, then increment and return the IP }
  begin
    runop(mem[rg[RIP]]);
    inc(rg[RIP]);
    step := rg[RIP];
  end;

procedure run;
  begin rg[RST]:=1; while rg[RST]=1 do step
  end;

procedure runa(adr:address);
  begin cput(rg[RIP]); cput(0); go(adr+1); run; rg[RIP]:=cpop;
  end;

procedure runr(reg:char);
  begin runa(rega(reg))
  end;


// format as hex in b4 style
function b4mat(v : value):string;
begin
  if v < 0 then result := Format('-%x',[-v])
  else result := Format('%x',[v])
end;

procedure WriteStack(pre : string; s:pstack; count:value);
  var i:integer=0;
begin
  Write(pre);
  Write('[');
  if count > 0 then for i := 0 to count-1 do begin
    if i>0 then Write(' ');
    Write(b4mat(s^[i]));
  end;
  Write(']');
end;

begin
  boot;
  term := TB4Device.create;
end.
