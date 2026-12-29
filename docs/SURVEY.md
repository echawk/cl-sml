# Standard ML programs to run

What open-source Standard ML there is on GitHub that cl-sml could run,
looked over on 2026-12-29: 49 repositories, from 85 lines to 427,000.  They
come from a search for the larger or better known repositories in the
language; it is not a list of everything.  None of these is in this
repository.

The programs that cl-sml runs already are elsewhere: HOL4 ([HOL4.md](HOL4.md)),
HaMLet (`hamlet/`), and 119 benchmark and test programs from the MLton and
LunarML collections (`t/realworld/`).

## What they need

- **A build file reader.**  Most programs come with a CM file (SML/NJ's
  Compilation Manager), an MLB file (MLton, the ML Kit), or both.  cl-sml
  reads both now ([PROJECTS.md](PROJECTS.md)).
- **ml-lex and ml-yacc.**  About 20 programs have grammars.  HOL's copies of
  both tools run in cl-sml, and the build file reader calls them.
- **`Posix`, `Unix`, `OS.IO`, sockets.**  The larger programs mention them,
  often in one file only (starting a process, a time stamp).  `src/compat/`
  has a part of `Posix`, and enough of `Socket` for programs to load.
- **`PrimIO`, `TextPrimIO`, `BinPrimIO`.**  cmlib, the ML Kit and MLton's
  sources.  Required by the Basis Library, and there since the survey.
- **Extensions of the language.**  Vector expressions `#[...]` (Successor
  ML, SML/NJ, MLton) in eleven programs, `callcc` (SML/NJ, MLton) in
  eight, foreign functions in the largest.  cl-sml has the first, or-patterns
  and `withtype` in signatures, and a `callcc` that can only escape.
- **One compiler only.**  Isabelle and CakeML's proofs need Poly/ML and its
  threads; quantomatic is written for it too.  Large programs usually hide
  the compiler behind one structure with a version for each (metis,
  opentheory, HOL4), and such a file for cl-sml is a few dozen lines.

## The order to try them

1. **Small programs with an MLB or CM file:** initool, wpp, parcom, smlpkg,
   hm, ml-mukanren, commandry.  They test the loaders and little else.
2. **Libraries that others build on:** qcheck, cmlib (needs `PrimIO`),
   sml-typed-abts.
3. **metis**, 28,000 lines.  An older version already runs as part of
   HOL4, it has its own tests, and it takes long enough to measure speed.
4. **Programs with ml-lex and ml-yacc:** tiger, TaPL-SML, MLPolyR, mixml.
5. **Logical frameworks:** twelf and celf.  Large, with many examples to
   check against, and in use.
6. **Proof assistants:** JonPRL, sml-redprl, athena.
7. **opentheory**, which is close to HOL4's own proof format.
8. **Compilers:** the ML Kit and MLton itself, compiled by cl-sml, the
   strongest test of conformance there is.

## What runs

On 2026-12-29, on SBCL 2.6 (x86-64), from their own build files.  Where the
result says "loads", every file compiles and its top level runs, and nothing
else was tried.

| Program | Files | Result |
|---|--:|---|
| twelf | 338 | passes its regression list (`TEST/regression.txt`): 29 configurations, each checked twice |
| celf | 204 | passes its regression list (`tests/sources.test`): all 61 files, from under a second to two minutes (`cml.clf`) |
| metis 2.4 | 1 | its test program prints the expected 926 lines (`test/result.ok`), but for 8 percentages from random models |
| opentheory | 1 | its test program prints the expected 593 lines; the tool makes a package repository and installs six theories |
| JonPRL | 343 | all 14 commands of its `make test` succeed, the longest in 5 s |
| sml-redprl | 317 | its `run-tests.sh` (57 proof files: 42 to accept, 15 to refuse) runs as expected with cmlib's current version; the slowest file takes 23 s. Loading needs a heap larger than SBCL's 4 GB (9 GB is enough) |
| MLton 20241230 | 607 | compiles programs to native executables (see below) |
| ML Kit | 249 | its Barry version, which writes simplified SML (`src/Compiler/barry.mlb`), loads in 68 s, compiles the ML Kit's own Basis Library and its 18 test programs (`test/barry`).  What it writes for 17 of them prints the expected output when cl-sml runs it; `life` needs `resetRegions`, which only the ML Kit has |
| qcheck | 154 | its tests run; those of `Int<N>`, `Bool` and `Char` pass.  `String/from-to`, `String/invalid` and `Date/from-to` fail because they expect what the Basis Library does not say (`fromString` stops at a character it cannot read; `Date.toString` writes days as `04`) |
| smlfmt | 1,993 | formats a small file as it should |
| wpp, ml-mukanren | 4, 1 | the examples in the sources give the results the comments say |
| initool, smlpkg | 3, 22 | run; one command of initool tried |
| parcom | 198 | its three examples give the expected results |
| cmlib | 190 | loads |
| sml-typed-abts | 217 | loads (its `example` needs a structure that is not in the repository) |
| mixml, miniprl, cmtool, interactive-lp, sequents, smackage | 14 to 239 | load; the last four with cmlib's current version |
| TaPL-SML (nine programs), hm, commandry, aplcompile, apltail, sml-lib's `algo` | 2 to 53 | load |

### MLton, run by cl-sml

MLton's sources load in about two and a half minutes into 2.5 GB.  They need
three things of their own: the files that its Makefile makes from `.boot`
files, the structure `MLton` of `lib/stubs/mlton-stubs/`, and a
`MLton.Process` with `spawn` on top of `ClSml.Process.start` (three lines).
With the run-time library that its `runtime/Makefile` builds, that MLton

- compiles a one-line program and the parts of the Basis Library it uses in
  22 s, calls the C compiler and the linker, and the executable runs;
- compiles MLton's regression tests: of the 36 tried (every seventh), all
  give the output that MLton's `.ok` files have;
- compiles `mlyacc` (88 s) and `mllex` (60 s).  From MLton's own grammar and
  lexer those write what is in MLton's sources, but for the prefix
  `Pervasive.`, which its Makefile adds;
- type-checks all of its own source in 7 minutes, with a control stack of
  2 GB.  Compiling itself runs out of a heap of 10 GB while it simplifies
  its first intermediate language; a machine with more memory might do it.

It needed five corrections of cl-sml, all with tests: functors that a functor
applies, constructors that a signature hides in a substructure, tags of
constructors in large matches, `Real32`, and starting processes.

What stops the others, as far as looked into:

- **names that only SML/NJ has on top level** (`revAppend`): abbot.
- **SML/NJ's compiler as a library**: MLPolyR, athena, smlformat.
- **files that are not in the repository**: interim, cluttex, timl, urweb,
  tiger, seqmod.  sml-cidre's CM file is out of date.
- **`INetSock`** and `NetHostDB`: ponyo.  A lexer rule that ml-lex refuses:
  modern-compiler.

metis and opentheory have a Makefile that joins their sources with a script,
`mlpp`.  Each has a file for Poly/ML, `PortablePolyml.sml`, in which
`PolyML.pointerEq` has to be `ClSml.pointerEq`.  wpp expects a type `word8` at
top level, as Moscow ML has it.

## The programs

Lines are those of SML files outside test, documentation and benchmark
directories.  *Particular* lists tools, extensions and compiler-specific
structures that the text mentions, *Basis* the less common structures of the
Basis Library.  Both come from a search of the text and can include a file
that only one compiler uses.

| Program | Lines | What it is | Build | Particular | Basis |
|---|--:|---|---|---|---|
| [ml-mukanren](https://github.com/chrisamaphone/ml-mukanren) | 85 | miniKanren in 85 lines | none |  |  |
| [hm](https://github.com/jozefg/hm) | 235 | Hindley-Milner type inference | CM |  |  |
| [wpp](https://github.com/kfl/wpp) | 323 | pretty printer after Wadler | none |  |  |
| [aplcompile](https://github.com/melsman/aplcompile) | 587 | APL to C | MLB smlpkg |  |  |
| [initool](https://github.com/dbohdan/initool) | 780 | edits INI files from the shell | MLB |  |  |
| [commandry](https://github.com/PerplexSystems/commandry) | 818 | command-line argument parsing | MLB |  |  |
| [sequents](https://github.com/ayberkt/sequents) | 878 | sequent calculus prover | CM | lex, yacc, SMLofNJ |  |
| [parcom](https://github.com/standardml/parcom) | 1,090 | parser combinators | CM MLB |  |  |
| [qcheck](https://github.com/league/qcheck) | 1,770 | property-based tests | CM MLB |  | Date |
| [sml-typed-abts](https://github.com/RedPRL/sml-typed-abts) | 1,822 | abstract binding trees | CM MLB | lex, yacc |  |
| [interim](https://github.com/eudoxia0/interim) | 2,153 | compiler for a small systems language | CM MLB | Compiler |  |
| [smlpkg](https://github.com/diku-dk/smlpkg) | 2,164 | package manager | MLB |  | Date |
| [smackage](https://github.com/standardml/smackage) | 2,398 | package manager | CM MLB | use, CM, SMLofNJ, PolyML | Posix |
| [smlformat](https://github.com/jluningp/smlformat) | 2,444 | code formatter | CM | `#[...]` |  |
| [miniprl](https://github.com/jozefg/miniprl) | 2,565 | proof refinement logic | CM |  |  |
| [TaPL-SML](https://github.com/Elderry/TaPL-SML) | 2,807 | the checkers of Pierce's book | CM |  |  |
| [seqmod](https://github.com/elpinal/seqmod) | 2,943 | module calculus, type checker | MLB |  |  |
| [cluttex](https://github.com/minoki/cluttex) | 3,518 | TeX build tool | MLB | `#[...]` | PackWord32Little |
| [bright-ml](https://github.com/elpinal/bright-ml) | 5,218 | ML with first-class modules | none | quotations |  |
| [tiger](https://github.com/sunchao/tiger) | 5,591 | Appel's Tiger compiler, finished | CM | lex, yacc |  |
| [modern-compiler-implementation-ml](https://github.com/prikhi/modern-compiler-implementation-ml) | 5,703 | Appel's Tiger compiler, exercises | CM | lex, yacc, quotations |  |
| [abbot](https://github.com/robsimmons/abbot) | 7,151 | generates abstract syntax modules | CM | lex, yacc |  |
| [MLPolyR](https://github.com/owo-lang/MLPolyR) | 7,989 | compiler with polymorphic records and cases | CM | lex, yacc, CM |  |
| [interactive-lp](https://github.com/chrisamaphone/interactive-lp) | 8,011 | Ceptre, linear logic programming | CM MLB | CM |  |
| [JonPRL](https://github.com/jonsterling/JonPRL) | 8,572 | proof assistant in the style of Nuprl | CM MLB | `#[...]`, Meta, CM, SMLofNJ |  |
| [apltail](https://github.com/melsman/apltail) | 10,050 | APL to typed array code | MLB smlpkg | Unsafe |  |
| [mixml](https://github.com/rossberg/mixml) | 10,456 | mixin modules on ML, interpreter | CM | lex, yacc, `#[...]`, CM, SMLofNJ | Date |
| [cmtool](https://github.com/kcrary/cmtool) | 10,853 | lexer and parser generators | CM MLB | CM, SMLofNJ |  |
| [celf](https://github.com/clf/celf) | 11,505 | concurrent logical framework | CM MLB | lex, yacc, CM, SMLofNJ | Timer |
| [sml-redprl](https://github.com/RedPRL/sml-redprl) | 11,719 | proof assistant for cubical type theory | CM MLB | lex, yacc, CM, SMLofNJ |  |
| [cmlib](https://github.com/standardml/cmlib) | 18,861 | data structures and I/O library | CM MLB | callcc, MLton, SMLofNJ | BinPrimIO, PackWord32Big, PackWord32Little, PrimIO, TextPrimIO, Word64 |
| [smlfmt](https://github.com/shwestrick/smlfmt) | 19,357 | code formatter | CM MLB | MLton | Posix |
| [metis](https://github.com/gilith/metis) | 28,027 | first-order prover (also inside HOL4 and Isabelle) | none | use, MLton, Mosml, PolyML | Date, Timer |
| [ponyo](https://github.com/eatonphil/ponyo) | 32,015 | library, formatter and package tool | MLB | ffi, use, Foreign, Thread, PolyML, MLton | INetSock, NetHostDB, Posix, Socket, Word64 |
| [timl](https://github.com/mit-plv/timl) | 36,546 | ML with time complexity in types | CM MLB | callcc, ffi, lex, yacc, SMLofNJ, CM, Compiler |  |
| [sml-lib](https://github.com/robsimmons/sml-lib) | 50,905 | a large personal library | CM MLB | ffi, `#[...]`, MLton, Unsafe, SMLofNJ | CharArray, Date, Int16, PackWord32Little, Posix, TextPrimIO and more |
| [mltonlib](https://github.com/MLton/mltonlib) | 55,627 | MLton's library collection | CM MLB | callcc, ffi, lex, yacc, `#[...]`, MLton, FixedInt, CML, Unsafe, Thread, SMLofNJ, CM | Array2, CharArray, Date, GenericSock, IEEEReal, INetSock and more |
| [opentheory](https://github.com/gilith/opentheory) | 61,273 | tools for proof packages | none | MLton, Mosml, PolyML | Date, Timer |
| [urweb](https://github.com/urweb/urweb) | 62,030 | compiler for web applications | CM MLB | ffi, lex, yacc, CM, Compiler, MLton, Thread | Date, Posix, Socket, Unix, UnixSock |
| [athena](https://github.com/AthenaFoundation/athena) | 62,412 | interactive proof language | CM MLB | ffi, lex, yacc, quotations, Unsafe, Thread, MLton, CM, SMLofNJ | CharArray, INetSock, Int8, Posix, Socket |
| [manticore](https://github.com/ManticoreProject/manticore) | 66,362 | compiler for parallel ML | CM MLB | ffi, lex, yacc, `#[...]`, CM, SMLofNJ | Date, IEEEReal, Posix, Unix, Word64 |
| [twelf](https://github.com/standardml/twelf) | 81,216 | logical framework | CM MLB | callcc, ffi, lex, yacc, `#[...]`, SMLofNJ, MLton, CM | Array2, CharArray, INetSock, Posix, Socket, Timer |
| [mosml](https://github.com/kfl/mosml) | 86,226 | Moscow ML: compiler in SML, run time in C | MLB | ffi, lex, yacc, quotations, use, `#[...]`, Mosml, Compiler | CharArray, Date, Socket, Unix |
| [sml-cidre](https://github.com/rowandavies/sml-cidre) | 109,976 | refinement type checker on the ML Kit | CM MLB | callcc, ffi, lex, yacc, CM, SMLofNJ, Unsafe, Compiler | Array2, BinPrimIO, CharArray, Date, IEEEReal, NetHostDB and more |
| [quantomatic](https://github.com/zxcalc/quantomatic) | 122,192 | diagrammatic proof assistant | none | callcc, ffi, use, PolyML, Thread, SML90, RunCall, SMLofNJ, CM | BinPrimIO, CharArray, INetSock, NetHostDB, Posix, Socket and more |
| [mlkit](https://github.com/melsman/mlkit) | 211,932 | SML compiler with regions | CM MLB smlpkg | ffi, lex, yacc, quotations, use, SMLofNJ | Array2, BinPrimIO, CharArray, Date, IEEEReal, INetSock and more |
| [TILT](https://github.com/RobertHarper/TILT-Compiler) | 235,668 | type-directed SML compiler | CM | callcc, ffi, lex, yacc, quotations, use, `#[...]`, Compiler, SMLofNJ, CM | Array2, BinPrimIO, CharArray, Date, IEEEReal, Posix and more |
| [mlton](https://github.com/MLton/mlton) | 250,809 | whole-program SML compiler | CM MLB | callcc, ffi, lex, yacc, `#[...]`, MLton, CML, Thread, Unsafe, FixedInt, CM, SMLofNJ | Array2, BinPrimIO, CharArray, Date, GenericSock, IEEEReal and more |
| [mlworks](https://github.com/Ravenbrook/mlworks) | 427,364 | commercial SML system | none | ffi, lex, yacc, use, Compiler, SMLofNJ | Array2, BinPrimIO, CharArray, Date, GenericSock, IEEEReal and more |
