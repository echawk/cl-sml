(*
 * (c) Andreas Rossberg 2013-2025
 *
 * Standard ML Basis Library
 *)

structure OS =
struct
  open OS

  structure Process :> OS_PROCESS =
  struct
    type status = int

    val success = 0
    val failure = 1

    fun isSuccess st = st = 0
    fun terminate st = (use{b = "OS.Process.terminate"} : status -> 'a) st
    (* cl-sml: runs what atExit was given, and then terminates *)
    fun exit st = (use{b = "OS.Process.exit"} : status -> 'a) st
    val atExit = use{b = "OS.Process.atExit"} : (unit -> unit) -> unit
    val sleep = use{b = "OS.Process.sleep"} : Time.time -> unit
    fun getEnv name = (use{b = "OS.Process.getEnv"} : string -> string option) name
    fun system command = (use{b = "OS.Process.system"} : string -> status) command
  end
end;
