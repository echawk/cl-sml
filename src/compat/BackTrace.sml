(*
 * cl-sml: SML/NJ's structure BackTrace, for programs that wrap their main
 * function in it.  There are no traces here.
 *)

structure BackTrace =
struct
  fun monitor f = f () : 'a
  fun trigger () = ()
end;
