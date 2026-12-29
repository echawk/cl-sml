(*
 * cl-sml: the Basis Library's optional structure Unix, for programs to load:
 * processes cannot be made yet, and execute raises OS.SysErr.
 *)

structure Unix =
struct
  type ('a, 'b) proc = 'a option * 'b option
  type signal = Posix.Signal.signal
  datatype exit_status = datatype Posix.Process.exit_status
  val fromStatus = Posix.Process.fromStatus

  local
    fun unsupported name = raise OS.SysErr ("Unix." ^ name ^ ": not supported", NONE)
  in
    fun executeInEnv (_ : string, _ : string list, _ : string list) : ('a, 'b) proc =
        unsupported "executeInEnv"
    fun execute (_ : string, _ : string list) : ('a, 'b) proc = unsupported "execute"
    fun textInstreamOf (_ : (TextIO.instream, 'a) proc) : TextIO.instream =
        unsupported "textInstreamOf"
    fun binInstreamOf (_ : (BinIO.instream, 'a) proc) : BinIO.instream =
        unsupported "binInstreamOf"
    fun textOutstreamOf (_ : ('a, TextIO.outstream) proc) : TextIO.outstream =
        unsupported "textOutstreamOf"
    fun binOutstreamOf (_ : ('a, BinIO.outstream) proc) : BinIO.outstream =
        unsupported "binOutstreamOf"
    fun streamsOf (_ : (TextIO.instream, TextIO.outstream) proc)
        : TextIO.instream * TextIO.outstream = unsupported "streamsOf"
    fun reap (_ : ('a, 'b) proc) : OS.Process.status = unsupported "reap"
    fun kill (_ : ('a, 'b) proc, _ : signal) : unit = unsupported "kill"
    fun exit (w : Word8.word) =
        OS.Process.exit (if w = 0w0 then OS.Process.success else OS.Process.failure)
  end
end;
