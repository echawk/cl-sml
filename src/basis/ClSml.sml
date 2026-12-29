(*
 * cl-sml: what programs may ask of this implementation beyond the Standard
 * ML Basis Library (like the structures MLton, PolyML and Unsafe elsewhere).
 *)

structure ClSml :>
sig
  (* Are two values the same object?  If so they are equal; if not, nothing
   * is said about them. *)
  val pointerEq : 'a * 'a -> bool
end =
struct
  fun pointerEq p = (use{b = "General.pointerEq"} : 'a * 'a -> bool) p
end;
