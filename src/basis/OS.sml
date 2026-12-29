(*
 * (c) Andreas Rossberg 2001-2025
 *
 * Standard ML Basis Library
 *
 * Note: Incomplete.
 *)

structure OS :> OS where type IO.iodesc = OS.IO.iodesc =
struct
  open OS

  (* cl-sml: system errors by their names in POSIX, as errorName has them.
   * The run time's own errors come without one (NONE). *)
  type syserror = string
  exception SysErr of string * syserror option

  val errors =
      [("acces", "Permission denied"), ("again", "Resource temporarily unavailable"),
       ("badf", "Bad file descriptor"), ("busy", "Device or resource busy"),
       ("child", "No child processes"), ("deadlk", "Resource deadlock avoided"),
       ("exist", "File exists"), ("fbig", "File too large"),
       ("intr", "Interrupted system call"), ("inval", "Invalid argument"),
       ("io", "Input/output error"), ("isdir", "Is a directory"),
       ("loop", "Too many levels of symbolic links"), ("mfile", "Too many open files"),
       ("mlink", "Too many links"), ("nametoolong", "File name too long"),
       ("nfile", "Too many open files in system"), ("nodev", "No such device"),
       ("noent", "No such file or directory"), ("noexec", "Exec format error"),
       ("nolck", "No locks available"), ("nomem", "Cannot allocate memory"),
       ("nospc", "No space left on device"), ("nosys", "Function not implemented"),
       ("notdir", "Not a directory"), ("notempty", "Directory not empty"),
       ("notsup", "Operation not supported"), ("notty", "Inappropriate ioctl for device"),
       ("nxio", "No such device or address"), ("perm", "Operation not permitted"),
       ("pipe", "Broken pipe"), ("range", "Numerical result out of range"),
       ("rofs", "Read-only file system"), ("spipe", "Illegal seek"),
       ("srch", "No such process"), ("toobig", "Argument list too long"),
       ("xdev", "Invalid cross-device link"), ("badmsg", "Bad message"),
       ("canceled", "Operation canceled"), ("dom", "Numerical argument out of domain"),
       ("fault", "Bad address"), ("inprogress", "Operation now in progress"),
       ("msgsize", "Message too long")]

  fun errorName e = e
  fun errorMsg e  =
      case List.find (fn (name, _) => name = e) errors of
        SOME(_, message) => message
      | NONE => e
  fun syserror s  =
      if List.exists (fn (name, _) => name = s) errors then SOME s else NONE
end;
