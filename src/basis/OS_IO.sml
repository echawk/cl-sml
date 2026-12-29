(*
 * cl-sml: Standard ML Basis Library, structure OS.IO
 * (not part of HaMLet's basis).
 *
 * The run time gives a program no I/O descriptors (they come from the
 * readers and writers of PrimIO, or from Posix), so that nothing can be
 * polled: the structure is here for programs that mention it.
 *)

structure OSIORep :> sig include OS_IO val ofInt : int -> iodesc end =
struct
  type iodesc      = int
  fun ofInt i      = i
  fun hash i       = Word.fromInt i
  val compare      = Int.compare

  type iodesc_kind = string
  fun kind (i : iodesc) = "FILE"
  structure Kind   =
  struct
    val file = "FILE"  val dir = "DIR"  val symlink = "LINK"  val tty = "TTY"
    val pipe = "PIPE"  val socket = "SOCK"  val device = "DEV"
  end

  type poll_desc   = {desc : iodesc, inp : bool, out : bool, pri : bool}
  type poll_info   = poll_desc
  exception Poll
  fun pollDesc i   = SOME {desc = i, inp = false, out = false, pri = false}
  fun pollToIODesc ({desc, ...} : poll_desc) = desc
  fun pollIn {desc, inp, out, pri}  = {desc = desc, inp = true, out = out, pri = pri}
  fun pollOut {desc, inp, out, pri} = {desc = desc, inp = inp, out = true, pri = pri}
  fun pollPri {desc, inp, out, pri} = {desc = desc, inp = inp, out = out, pri = true}
  fun poll (descs : poll_desc list, timeout : Time.time option) = descs
  fun isIn ({inp, ...} : poll_info)  = inp
  fun isOut ({out, ...} : poll_info) = out
  fun isPri ({pri, ...} : poll_info) = pri
  fun infoToPollDesc i = i
end;

structure OS =
struct
  open OS
  structure IO : OS_IO = OSIORep
end;
