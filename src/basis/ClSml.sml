(*
 * cl-sml: what programs may ask of this implementation beyond the Standard
 * ML Basis Library (like the structures MLton, PolyML and Unsafe elsewhere).
 *)

structure ClSml :>
sig
  (* Are two values the same object?  If so they are equal; if not, nothing
   * is said about them. *)
  val pointerEq : 'a * 'a -> bool

  (* The parser reads the vector expression #[e, ...] as an application of
   * this to a list. *)
  val vector : 'a list -> 'a vector

  (* The descriptors of standard input, output and error: 0, 1 and 2. *)
  val ioDesc : int -> OS.IO.iodesc

  (* End the process at once with an exit code from 0 to 255: what atExit was
   * given is not run and buffers are not written. *)
  val exitNow : int -> 'a

  (* What the host says of itself, as Posix.ProcEnv.uname lists it. *)
  val uname : unit -> (string * string) list
end =
struct
  fun pointerEq p = (use{b = "General.pointerEq"} : 'a * 'a -> bool) p
  val vector = Vector.fromList
  val ioDesc = OSIORep.ofInt
  fun exitNow n = (use{b = "OS.Process.terminate"} : int -> 'a) n
  val uname = use{b = "ClSml.uname"} : unit -> (string * string) list
end;
