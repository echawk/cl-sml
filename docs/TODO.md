# Project Todo

- [ ] Continue SML97 conformance work.  The default pipeline is the native
  checker (`src/types/`) and the CL backend; HaMLet is only a test oracle
  (`cl-sml/hamlet-oracle`) and a large test program.
  - [x] Own corpora: `t/conformance/core` 63/63 and `t/conformance/modules`
    57/57 with `--native`.
  - HaMLet's conformance programs (`hamlet/test/*.sml`, judged by
    `hamlet/test/CONFORMANCE.txt`), default pipeline, 2026-11:
    - Must be accepted and run: 20/23 (was 17/23).  Fixed: `exhaustive`
      (a match on all 256 chars is exhaustive), `id` (symbolic type
      constructors such as `&`), `valrec` (`val rec` may rebind a
      constructor other than `true`, `false`, `nil`, `::` and `ref`: the
      name is a variable afterwards (rule 26), and the binding raises Bind
      because rule 126 matches the constructor against the function, as
      HaMLet does; `fun` rebinding a constructor is still rejected).
      Failing: `abstype` and `fun-case` (notes 4 and 5: infeasible together
      with `abstype2` / in general; HaMLet fails them too), `functor-poly`
      (HaMLet fails it too).
    - Must be rejected or warned: 9/9.  `dec-strdec`: overloading is
      resolved per sequence of core declarations, the largest text that the
      Definition allows, so cases B, C and B' are accepted as in MLton, and
      B'' and C' are rejected (required).
  - The regression tests of MLton and the ML Kit (`regression/`, `test/` in
    their repositories; not copied here, they have their own licences), each
    program run by `cl-sml --run` and its output compared, 2026-12:
    - MLton: 172 of the 252 with an expected output give it, and all 117 of
      `regression/fail` are rejected.  ML Kit: 119 of 170.
    - Most others need what is not Standard ML or optional in the Basis:
      `MLton.*` (threads, signals, finalizers, `size`), `Real32` (added since),
      `Word5` and the like, `INetSock`, `WideChar`, Kit's `prim` and regions, old Basis
      names, or continuations thrown to twice.
    - Sizes and limits that the Basis leaves open: 63-bit int, 62-bit word,
      `Vector.maxLen`, `101.0` for `Real.toString 101.0` (MLton: `101`), `~0`.
    - Kept apart from both on purpose: `Char.fromString "\""` is
      `SOME #"\""`; `val rec C = fn ...`, C a constructor, raises Bind, as the
      Definition's rule 126 and HaMLet have it; `0w1` read in hexadecimal is
      the 0 before `w1` (as in MLton, not in the Kit).
    - Matter of interpretation: `flexrecord2`, `undetermined2` rejected,
      as HaMLet does.
  - Real-world corpus (`t/realworld/run.sh`, `MODES=native`, 119 programs
    from external/benchmarks and LunarML's tests): 98/119 (was 96/119;
    fixed bm-mlyacc and ln-mlbasis-scan-word).  Failures by class:
    - Non-standard extensions (out of scope): SMLofNJ.Cont (cml-sieve,
      pingpong), Int54 (int54), numeric literals with `_` (int-inf) and
      hexadecimal reals (real, real-intinf), a `;` before `end` in a `let`
      body (dlx), datatypes and `type` declarations that use an enclosing
      type variable (core-equality, core-local_datatype; Successor ML,
      ruled out by Definition section 2.9), `Word.wordSize = 64` required
      (core-xorshift64).
    - Optional Basis structures not provided: Posix (plclub-ray),
      WideChar/WideString (widestring-*).
    - Program bug (also fails under the reference compilers): barnes-hut.
    - Word size: mandelbrot-rat assumes `Word.wordSize >= Int.precision`
      (`Word.~>>` of `Word.fromInt n` for n near 2^62); our word is 62
      bits.  The Basis allows any word size, so not a bug, but every
      common compiler has a word at least as wide as int.
    - Time-outs (performance, 120 s): none on 2026-12-22 (x86-64, SBCL
      2.6.10; the two CML programs not run, no reference compiler there).
      The slowest: mc-ray 34 s (functions stored in data, called with
      tuples of reals, so the reals are boxed), simple 20 s, fft 14 s,
      mandelbrot-rat 12 s, id-ray 5 s (was 25 s), aobench and mandelbrot
      4 s.
  - [x] A structure declared by `let` (or by `local` inside one) is
    evaluated each time the expression is, with members of its own: they
    are lexical variables (`lexical-structure-form` in `src/ir.lisp`), so
    `fun mk n = let structure S = struct val k = n end in fn () => S.k end`
    no longer shares `k` between calls.  Exceptions are fresh per
    evaluation; datatype constructors and the members a functor instance
    binds only at run time are still global (same tags each time).
  - Extensions beyond the Definition that real programs need: or-patterns
    `(p | q)` in rules and `fun` clauses, vector expressions and patterns
    `#[a, b]`, `withtype` in signatures, `where S = T` for structures.  Not
    there: or-patterns in `val`.  Nothing
    checks that the alternatives of an or-pattern bind the same variables.
  - Known gap: in a functor's body, a structure declared by `let` that
    opens the functor's argument does not see its members ("unbound
    variable" when run).
  - Remaining, in priority order:
    1. Performance of the slow programs above (boxed reals in closures'
       arguments and results).
    2. Optional Basis structures (Posix subset, Unix, WideChar/WideString)
       if programs need them.
    3. A word as wide as int (63 bits) to match other compilers.
  - [x] Core tuples, unit, patterns, records, exceptions, local declarations,
    type annotations/metadata, file loading, package namespaces, and REPL.
  - [x] Load all files in `hamlet/basis/all.sml` and `hamlet/hamlet.sml`.
  - [x] Load HOL4 (`HOL/`) up to `bossLib`, proving its theories
    (`scripts/hol4`, [HOL4.md](HOL4.md)).  `scripts/test-hol` is the quick
    check: the 170 files up to the kernel, with their own shims
    (`t/testdata/hol-shims/`), and checks that build types, terms and a
    theorem.  Next: the theories after `bossLib`.
  - [ ] Loaders for MLB and CM files, which nearly every other program needs
    ([SURVEY.md](SURVEY.md) lists 49, with what they need and an order).
- [ ] Replace shallow module handling with explicit module/signature
  elaboration; retain CL packages as the external namespace substrate.
  With the HaMLet checker, structure members and constructor/variable
  status come from its elaboration (see below); without it, the parser
  tracks identifier status and fixity per package (`src/parser.lisp`),
  ascribed structures export what their signature's specifications
  name, and only names behind an `open` of an unknown structure fall back
  to guessing constructors from capitalization.
- [x] SML97 front end: a lexer (`src/lexer.lisp`) and a recursive-descent
  parser with scoped fixity, types, signatures and structure expressions
  as ASTs (`src/parser.lisp`).  Infix applications are pair applications.
- [ ] Distinguish word from int without a checker (with HaMLet, overloaded
  operators are specialized and word arithmetic is modular; without it `~`
  on words is special-cased only for literals).
- [x] SML97 static semantics via HaMLet (git submodule `hamlet/`, unmodified)
  through `t/hamlet-oracle/hamlet-check.sml` and `src/type-checker.lisp`.  The checker runs before
  our parser in `compile-sml-program-string`, file loading and the REPL;
  `(enable-hamlet-type-checker)` turns it on, and `scripts/build-repl.sh` preloads it
  into the `cl-sml` image.  The REPL prints HaMLet's inferred types.
- [x] Use HaMLet's elaboration in code generation.  `t/hamlet-oracle/hamlet-check.sml`
  reports facts keyed by source position (`src/static-facts.lisp`), which the
  parser and compiler consult, for files and REPL phrases alike:
  - identifier status decides constructor vs variable patterns
  - overloaded operators are compiled for their resolved type (modular
    word/word8 arithmetic, flooring `div`, char/string comparisons)
  - structure members are those of the elaborated, ascribed environment
  - datatype replication binds the replicated constructors
  - infix applications of user operators are compiled as pair applications
- [ ] Further uses of HaMLet's types: specialize `=` (vectors compare
  structurally), declare CL types from inferred types, and retire
  `register-sml-binding-type` / `infer-sml-ast-type` once the checker is
  always on.
- [x] Keep one checker session per SML package.
- [ ] Complete the Basis features required by HaMLet, especially TextIO input,
  files, OS paths, command-line handling, arrays, and vectors.
  - Checked against the Basis Library's text at the edges, 2026-12-22
    (tests `basis-edge-cases`, `math-edge-cases`,
    `closed-and-failing-streams`, `file-system-errors-and-names`).
    `TextIO.StreamIO` and `BinIO.StreamIO` are in `src/streams.lisp`.
    `IEEEReal.setRoundingMode` has only `TO_NEAREST` outside SBCL.
  - Compared name by name with the signatures in MLton's sources,
    2026-12-29: the required structures are complete.  Optional ones that
    are missing: `Posix` and `Socket` (only what `src/compat/` has), `Unix`
    (in `src/compat/` only for programs to load), `Windows`, the network
    databases, `Wide*`, the sizes of
    `Int<N>` and `Word<N>` other than 8, 16, 31, 32, 63 and 64, and the
    functors `StreamIO` and `ImperativeIO`.
  - `Word8Array.array`, `Word8Vector.vector` and the other monomorphic
    sequences are the polymorphic types at their element, where the Basis
    has abstract types: programs that confuse the two are accepted.
  - Since 2026-12-29: `LargeWord` is `Word64` and `SysWord` too;
    `PackWord<N>{Big,Little}` and `PackReal{Big,Little}`; `Real32` with its
    `PackReal32`, vectors and arrays; all of `OS`
    (`OS.IO` has the structure but nothing to poll); `PrimIO`, readers and
    writers; `BoolVector`, `IntArraySlice`, `RealArray2` and so on for nine
    types; characters are the 256
    of the Definition, and text files are read and written as bytes.
- [x] Emit inspectable Common Lisp from expressions, declarations, and files.
- [x] Show the Lisp generated for a binding after it was compiled
  (`sml-lisp-source`, `show-sml-lisp`; REPL `:lisp`), for a phrase without
  running it (`sml->lisp`; REPL `:expand`), echo it (`:show-lisp`), and
  `:disassemble`.  Records are kept per SML package with the binding's SML
  file and line; the HaMLet checker's own package is not recorded.
- [x] Report per-phase compile times (`with-sml-phase-timings`, REPL `:time`,
  `cl-sml --time`); `cl-sml --run FILE` and `--emit-lisp FILE`.
- [x] Emitted artifacts are deterministic (gensyms numbered per program),
  have one top-level form per declaration with a `;;; file.sml:LINE: fun f`
  comment, print in the SML package, and shadow SML names that collide with
  CL symbols.  The Lisp compiler's notes on generated code are hidden unless
  `*show-lisp-compiler-output*`.
- [ ] Add dependency manifests for `use`, full SML-to-CL source maps (below
  declaration level), and a compile-project API returning source, FASL and
  dependency paths.
- [ ] Cache the FASLs of loaded SML files, keyed by a hash of the source, the
  checker state and the cl-sml version.
- [x] Add basic CL interop through `sml-value`, `(setf sml-value)`,
  `sml-function`, `call-sml`, and `with-sml-package`.
- [ ] Add module handles, generated uncurried wrappers, and a conservative
  `with-sml-syntax` API.
- [x] Add `build-hamlet`, the intended preloaded `cl-hamlet` image recipe and
  executable smoke test.
- [x] Produce `cl-hamlet` on SBCL (`./build-hamlet`; needs the 1GB control
  stack that `build-hamlet` bakes in via `:save-runtime-options`).
- [-] (Dropped: `build-hamlet`/`cl-hamlet` were removed; HaMLet is test-only.) Preload/cache the elaborated basis in the `cl-hamlet` image so startup
  does not re-elaborate `hamlet/basis` each time.
- [ ] Portability (ECL, ABCL): self tail calls are compiled as jumps, but
  other tail calls (`fun even ... and odd ...`, CPS) still take a stack
  frame per call outside SBCL.  ABCL's interpreter (REPL, `:compile nil`)
  overflows its fixed thread stack at around a thousand nested SML calls.
- [ ] Evaluate `cl-iparse` as a future grammar implementation.
- [ ] Evaluate `rewrite-cl` for typed normalization and backend rewrites.
- [ ] Prototype an optional Coalton backend only after a backend-neutral typed
  IR exists; see `PLAN.md`.
  - Ensure this is entirely optional; based on whether we are able to typecheck (ie hamlet.sml exists).
