(* What HOL's sources find at top level before anything of HOL is loaded:
   Poly/ML's SML90 and what tools-poly/hol.ML declares. *)
structure SML90 = struct exception Interrupt end
exception Interrupt = SML90.Interrupt
exception Io = IO.Io
exception SysErr = OS.SysErr
(* "awfulness to make the environment look like Moscow ML's"
   (tools-poly/poly/poly-init2.ML) *)
structure PolyWord8 = Word8
structure Word8 =
struct
  open PolyWord8
  fun toLargeWord w = Word.fromLargeWord (PolyWord8.toLargeWord w)
end
structure HOL_First = struct end
