B4 is a small forth-like virtual machine that
runs atop many different software stacks.

We use 'tanco' to test. Implementations live in `imp/`.
Run `./test` for every language, `./test pas` for Pascal,
`./test pas b4 b4i` for selected suites, or `./test -- b4` for the
basic suite on every implementation.

Current focus is implementing the machine in bend.

Git workflow:

- Do not commit to `main`. Commit on a branch and open a pull request against `main` for review.

When using Bend:

- run `bend guide` to learn it
- use `imp/bend/LAWS.bend` to keep important rules
- run `bend imp/bend/PROOF.bend` before committing
- parallelize the code whenever possible

Project reference:

- `b4a` is the VM's assembly language. `b4i` is the interactive
  assembler/debugger used for testing and direct interaction.
- The VM has a data stack (`ds`) for parameters/results and a control
  stack (`cs`) for return addresses and loop counters. Stack diagrams
  use `( before -- after )`, with the top of the stack on the right.
- Memory addresses `0x0000..0x007F` hold 32 named, 4-byte registers
  (`@` through `_`); `0x0080..0x00FF` hold system variables. Consult
  `b4a/bios.b4a` for the BIOS memory layout rather than assuming a fixed
  application start address.
- Register operations include `@R` (fetch), `!R` (store), and `^R`
  (invoke code at the address held in R). By convention, `@_` is the
  assembly/heap write pointer (`here`), and `@^` is the dictionary head
  (`last`). See `doc/registers.org` for details and exceptions.
- Opcodes use two-letter mnemonics, such as `ad` (add) and `sw` (swap).
  See `doc/opcodes.org` and `b4-tests.org` for instruction semantics and
  examples rather than maintaining a separate opcode summary here.

Interactive assembler:

- See `doc/b4i.org` for syntax and the feature support matrix across
  implementations, and `b4i-tests.org` for interpreter tests.
- In calculator mode, hexadecimal numbers such as `AA` and `1234`
  push values; character literals use a leading quote, such as `'a`.
  Opcodes execute immediately. Assembly mode writes bytes instead.
- `:labelname` defines a label; `:100 AA BB` writes bytes at address
  `0x100`.
- Useful commands: `?d` (data stack), `?c` (control stack), `?i`
  (instruction pointer), `?R` (register R), `?100` (16-byte memory dump),
  `/s` (single step), and `/q` (quit).

BIOS and Forth layer:

- `b4a/bios.b4a` supplies BIOS services; `b4a/b4f.b4a` supplies the
  Forth-like dictionary and REPL. See `b4a/b4f.b4a.org` for the literate
  source and explanation.
- Dictionary entries contain a 4-byte link to the previous entry, a
  counted name string, then code/data. The `.^` assembler macro builds
  these linked entries.
- `b4a/mm.b4a` is a memory allocator, tangled from `b4a/mm.b4a.org`.
  `imp/lean/B4/MM.lean` has the same code inline. Change all three together;
  `imp/mm-sync-test.sh` compares them. See `doc/memory.org` for the RAM layout.
- The Forth layer provides `find`, `exec`, `words`, `repl`, and `try-num`.
  Its `^X` utility uses `dc rt` to execute an address from the data stack.

Pascal implementation workflow:

- Build the interactive interpreter with `make -C imp/pas b4i`, then run
  `./imp/pas/b4i` (or use `make -C imp/pas runi`). The Makefile also has targets
  for the other Pascal executables; its default target prints usage.
- Run `./test pas b4` for VM tests and `./test pas b4i` for interpreter
  tests. Both build `b4i` and invoke `tanco` with the corresponding
  top-level test document.
- Key sources: `imp/pas/ub4.pas` (VM), `imp/pas/ub4i.pas` (interactive
  interpreter), and `imp/pas/ub4asm.pas` (assembler).


## Board and methodology

This repository is on the public [B4 & Tanco board](https://github.com/orgs/tangentcode/projects/8).

- **Main branch:** `main`. The manager agent (tangentbot) merges Ready pull requests into `main`. For a pull request with the `human-review` label, it does so only after Michal moves the card to Ready.
- **Staging branch:** `work`.
- **Staging environment:** [b4vm.org](https://b4vm.org) itself is staging for now, and it serves `work`.
- **Workers:** run on tcode, the shared build machine, never on Michal's personal computer. tcode never runs a full test suite. Workers run only targeted tests (for example `./test pas` or `./test pas b4 b4i`).
- **Automated reviewer:** Codex. Request a review with `@codex review` from a human account. Codex ignores review requests from the bot app. The maximum is 10 review rounds. After 10 rounds without a clean pass, the pull request goes to Needs Input.
- **Ops agent:** cornerbot, for root-level and host changes.
- **Manager agent:** tangentbot (Triage, briefs, and the review and merge of Ready pull requests). tangentbot approves Triage tickets into Backlog and asks Michal only when it needs input.
- **`human-review`:** issues with this label stay in Triage until Michal moves them. Their pull requests go to Human Review after staging and stay there until Michal moves them to Ready.
- **`fast-track`:** jumps the queue at every swarm step ([methodology#60](https://github.com/tangentcode/methodology/issues/60)).
- **`slow-track`:** reserve work. The fill skips it until Michal says to burn spare tokens, or in the last day before his Grok token reset (Thursday 23:00 to Friday 23:00 America/New_York).
- **Full suite:** `./test` (every implementation, every suite). There is no GitHub Actions workflow for this yet. Until there is one, the full suite still must not run on tcode.
