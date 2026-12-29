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

  (* What POSIX's stat (true) or lstat (false) says of a file: its device,
   * serial number, mode with the kind of file, links, user, group, size, and
   * the Unix times of access, modification and change. *)
  val fileStatus : string * bool -> int list

  (* Processes.  start (program, arguments, pipes) starts one: a program
   * without a slash is looked for in PATH, and pipes says whether its standard
   * input and output are pipes, for the function pipes, or this process's.
   * Its process id. *)
  structure Process :
  sig
    val start : string * string list * bool -> int
    val pipes : int -> TextIO.instream * TextIO.outstream
    (* Copy this process: 0 in the copy, and here its process id.  OS.SysErr
     * where that cannot be done (outside SBCL, or with several threads). *)
    val fork : unit -> int
    val children : unit -> int list
    val ended : int -> bool
    (* Wait for the end of a process: its exit code. *)
    val wait : int -> int
    val kill : int * int -> unit
    val exitCode : OS.Process.status -> int
    val status : int -> OS.Process.status
  end
end =
struct
  fun pointerEq p = (use{b = "General.pointerEq"} : 'a * 'a -> bool) p
  val vector = Vector.fromList
  val ioDesc = OSIORep.ofInt
  fun exitNow n = (use{b = "OS.Process.terminate"} : int -> 'a) n
  val uname = use{b = "ClSml.uname"} : unit -> (string * string) list
  val fileStatus = use{b = "ClSml.fileStatus"} : string * bool -> int list
  structure Process =
  struct
    val start = use{b = "ClSml.startProcess"} : string * string list * bool -> int
    val pipes = use{b = "ClSml.processPipes"} : int -> TextIO.instream * TextIO.outstream
    val fork = use{b = "ClSml.fork"} : unit -> int
    val children = use{b = "ClSml.childProcesses"} : unit -> int list
    val ended = use{b = "ClSml.waitedProcess"} : int -> bool
    val wait = use{b = "ClSml.waitProcess"} : int -> int
    val kill = use{b = "ClSml.signalProcess"} : int * int -> unit
    val exitCode = use{b = "ClSml.identity"} : OS.Process.status -> int
    val status = use{b = "ClSml.identity"} : int -> OS.Process.status
  end
end;
