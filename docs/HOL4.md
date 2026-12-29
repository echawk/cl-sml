# HOL4 in cl-sml

cl-sml loads HOL4 up to `bossLib`, the environment that HOL4's `hol` command
starts with, and proves the theories on the way with HOL4's own proof
scripts.  The sources are those of the submodule `HOL/` (dbf9bb4, October
2026) with the standard kernel.

    git submodule update --init HOL        # 150 MB
    scripts/hol4                           # bossLib, then t/hol/smokeScript.sml
    scripts/hol4 --core hol.core numLib    # stop at a module, save the image

`t/hol/smokeScript.sml` is a theory in HOL4's current syntax (`Datatype`,
`Definition`, `Theorem`, `Proof`) whose proofs use the simplifier, the
arithmetic decision procedure, metis and `EVAL`.

From nothing this took 12 min 52 s (2026-12-29, SBCL 2.6.10, one core of a
shared x86-64 cloud machine, other work running): 758 files of HOL4 loaded
and 53 of its theories proved, with 5,119 theorems saved.  The longest are
`pred_set` (50 s), `cardinalityCore` (43 s) and `set_relation` (26 s).  With
the theories made before it takes about 5 min.  Two runs gave the same
theory files, byte for byte.

SBCL only so far: a script runs in a fork of the image, and the memory it
takes is more than the other Lisps' defaults.  2.6.10 is what was used.

## How it is loaded

HOL4 is built by Holmake, which is written for Poly/ML and Moscow ML and
starts one process for each theory.  `t/hol/holbuild.lisp` does that part of
its work which one Lisp image needs:

- It finds the file of each module and loads what the module mentions
  first (the rule of HOL4's Holdep).
- It makes HOL4's lexers and its ML-Yacc parser with HOL4's own mllex and
  mlyacc, run by cl-sml.
- It turns HOL4's extended syntax into plain SML with HOL4's own
  `HOLSource`, once that is loaded.
- For `fooTheory` it runs `fooScript.sml` in a fork, which proves the
  theorems and writes `fooTheory.sig`, `.sml` and `.dat`; then it loads
  these.  They stay in `.cache/hol/theories/`, so a theory is proved once.

HOL4's sources are used as they are but for three constants
(`*patches*`): `val zero = 0` in `Arbnumcore` and `Arbintcore` takes it for
granted that `int` has no bounds, as in Poly/ML.

## What HOL4 wants from its compiler

| What | In cl-sml |
|---|---|
| Unbounded `int` | only in the two files above; elsewhere 63 bits do |
| `Word64`, `PackWord32Big` (SHA-1, MD5) | in the Basis now |
| Strings of bytes, holding UTF-8 | since this work; before, a character could be above 255 |
| Quotations | translated by HOL4's `HOLSource` |
| `PolyML.pointerEq`, for speed | `ClSml.pointerEq` |
| Pretty printing of values, saved heaps, threads, `SML90` | small stand-ins in `t/hol/shims/`, or left out |
| `fun` with the name of a constructor, `before x` without `op` | accepted, though the Definition is stricter |

The stand-ins replace `FixedInt`, `MLSYSPortable`, `Systeml` and the
declarations that HOL4's `tools-poly/` makes before it loads anything.

## What it showed about cl-sml

HOL4 is the largest program cl-sml has run.  These were wrong or missing,
and each has a test now (the end of `t/semantics-tests.lisp`):

- A structure declared by `local` or `let` replaced a structure of the
  same name around it, and in a functor's body was not always found.
- A `val` in the body of a `local` did not hide a variable of the same
  name declared before the `in`.
- After `open P`, a structure `U` of P could not itself be opened in the
  same file, or in the body of another structure; and where `U` replaced an
  earlier structure, the earlier one's members were still looked up.
- Curried functions whose body reduces to another function could be called
  with the wrong number of arguments.  This was new in 230042a
  (2026-12-22), stopped the kernel from loading, and was fixed in d0f4197.
- Text outside ASCII, `LargeWord` with 62 bits, `PackWord` and `PackReal`,
  the field types of an unresolved flexible record, `op ::` as an argument.
- `OS`: errors by name, `atExit`, `sleep`, `access` with modes, `setTime`,
  `readLink`, `fileId`, and `rename` and `system` after `chDir`.

## What is not done

- Theories beyond `bossLib`: words, reals, finite maps, strings and the
  rest of `src/`, and the examples.  Nothing in them is known to fail; they
  have not been tried.
- HOL4's own regression tests (`selftest.sml`) and the kernels other than
  the standard one.
- The interactive `hol`, with its printer of theorems at the prompt.
- Loading theories in parallel, as Holmake does.
- The generated theories are not compared with those that Poly/ML makes.
  The proofs are checked by the same kernel code, so that an error in
  cl-sml, not in a proof, is what such a comparison could find.
