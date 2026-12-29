# Programs of many files

`cl-sml --run FILE [ARGUMENT...]` and `(cl-sml:load-sml-project FILE)` take
the file that describes a program, as well as a single SML file:

- **MLB files** (`.mlb`, MLton and the ML Kit): the files in the order
  given, each once.
- **CM files** (`.cm`, SML/NJ's Compilation Manager): the files a
  description lists, sorted so that a file comes after those that define the
  modules it mentions; `#if` lines and `bind` options are understood.

`src/project.lisp` does this.  `(cl-sml:sml-project-items FILE)` returns the
files in the order they are loaded, without loading them.

```
cl-sml --run twelf/TEST/mlton-regression.mlb regression.txt
cl-sml --path SMACKAGE=$HOME/smackage --run parcom/examples.cm
```

## Names in paths

`$(NAME)` in an MLB file and `$NAME` in a CM file stand for a directory:
`--path NAME=DIR`, or `cl-sml:*sml-path-variables*`, or the environment.

The libraries of a compiler, `$(SML_LIB)/...` and `$/...`, are these:

| Library | Here |
|---|---|
| `basis/*.mlb`, `$/basis.cm` | cl-sml's Basis Library, always there |
| `mlyacc-lib`, `$/ml-yacc-lib.cm` | the copy in the `HOL/` submodule |
| `smlnj-lib/...`, `$/smlnj-lib.cm`, `$/pp-lib.cm` ... | the SML/NJ Library's sources, if the path variable `SMLNJ_LIB` names their directory; they are not part of cl-sml.  MLton's `lib/smlnj-lib/` has them |

`cl-sml:*sml-library-files*` adds others.

## ml-lex and ml-yacc

A `.lex` or `.grm` file in a CM file, or a missing `X.lex.sml`, `X.grm.sig`
or `X.grm.sml` in an MLB file whose `X.lex` or `X.grm` is there, is made with
HOL4's copies of the two tools (the `HOL/` submodule), which cl-sml compiles
the first time.  The files go to `~/.cache/cl-sml/generated/`
(`cl-sml:*sml-generated-directory*`), not into the program's directory.
Files that a program's own Makefile makes have to be there already.

## What other compilers have

Many programs mention `SMLofNJ`, `Unsafe`, `MLton`, `Posix` and the like.  A
program that does gets the files of `src/compat/` for them, unless it defines
a structure of that name itself.  They hold the parts that programs use and
the Basis Library can express, and say at the top what they leave out:

- a continuation (`callcc`) can only be thrown to while its `callcc` runs;
- `Unsafe` checks bounds;
- `Unix` starts programs and talks to them through pipes; `Posix` reads and
  writes files, knows their owners, modes and times, and forks (on SBCL), but
  its `exec` runs the program as a child, waits for it and exits as it did;
- `Signals` never delivers a signal, and `Socket` only has types.

## Limits

- Each file of an MLB file sees the structures, signatures and functors that
  its basis has: where a name means another module than the last one of that
  name, the loader puts a `structure A = B` before the file.  What a basis
  hides is not an error to mention, though, and the values, types and
  fixities of the top level are not hidden.
- What a CM library hides is visible all the same.
- Everything goes into one SML package.
- SML/NJ's own compiler (`$smlnj/compiler/...`, `$smlnj/viscomp/...`) is not
  there.
