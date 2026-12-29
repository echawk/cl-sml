(*
 * cl-sml: the Basis Library's optional structure Unix, for programs to load.
 * A program without a slash in its name is looked for in PATH.  One that a
 * signal ends has an exit code over 128, as in a shell.
 *)

structure Unix =
struct
  (* A process id, and the exit status once it has been waited for. *)
  type ('a, 'b) proc = {pid : int, streams : TextIO.instream * TextIO.outstream,
                        status : OS.Process.status option ref}
  type signal = Posix.Signal.signal
  datatype exit_status = datatype Posix.Process.exit_status
  val fromStatus = Posix.Process.fromStatus

  local
    fun start (program, arguments) : ('a, 'b) proc =
        let val pid = ClSml.Process.start (program, arguments, true)
        in {pid = pid, streams = ClSml.Process.pipes pid, status = ref NONE} end

    (* The pipes are of characters, which are bytes. *)
    fun byteReader ins =
        BinPrimIO.RD
          {name = "Unix", chunkSize = 4096,
           readVec = SOME (fn n =>
             Byte.stringToBytes
               (case TextIO.canInput (ins, n) of
                    SOME k => TextIO.inputN (ins, Int.max (k, 1))
                  | NONE => TextIO.inputN (ins, 1))),
           readArr = NONE, readVecNB = NONE, readArrNB = NONE, block = NONE,
           canInput = NONE, avail = fn () => NONE, getPos = NONE, setPos = NONE,
           endPos = NONE, verifyPos = NONE, close = fn () => TextIO.closeIn ins,
           ioDesc = NONE}
    fun byteWriter out =
        BinPrimIO.WR
          {name = "Unix", chunkSize = 4096,
           writeVec = SOME (fn slice =>
             (TextIO.output (out, Byte.bytesToString (Word8VectorSlice.vector slice));
              TextIO.flushOut out;
              Word8VectorSlice.length slice)),
           writeArr = NONE, writeVecNB = NONE, writeArrNB = NONE, block = NONE,
           canOutput = NONE, getPos = NONE, setPos = NONE, endPos = NONE,
           verifyPos = NONE, close = fn () => TextIO.closeOut out, ioDesc = NONE}
  in
    val execute = start
    fun executeInEnv (program, arguments, environment) =
        start ("/usr/bin/env", "-i" :: environment @ program :: arguments)
    fun textInstreamOf ({streams, ...} : (TextIO.instream, 'a) proc) = #1 streams
    fun textOutstreamOf ({streams, ...} : ('a, TextIO.outstream) proc) = #2 streams
    fun binInstreamOf ({streams, ...} : (BinIO.instream, 'a) proc) =
        BinIO.mkInstream
          (BinIO.StreamIO.mkInstream (byteReader (#1 streams), Word8Vector.fromList []))
    fun binOutstreamOf ({streams, ...} : ('a, BinIO.outstream) proc) =
        BinIO.mkOutstream
          (BinIO.StreamIO.mkOutstream (byteWriter (#2 streams), IO.BLOCK_BUF))
    fun streamsOf p = (textInstreamOf p, textOutstreamOf p)
    fun reap ({pid, streams = (ins, out), status} : ('a, 'b) proc) =
        case !status of
            SOME s => s
          | NONE =>
              let
                val () = TextIO.closeOut out handle IO.Io _ => ()
                val s = ClSml.Process.status (ClSml.Process.wait pid)
              in
                TextIO.closeIn ins handle IO.Io _ => ();
                status := SOME s;
                s
              end
    fun kill ({pid, ...} : ('a, 'b) proc, signal) = ClSml.Process.kill (pid, SysWord.toInt signal)
    fun exit (w : Word8.word) = OS.Process.exit (ClSml.Process.status (Word8.toInt w))
  end
end;
