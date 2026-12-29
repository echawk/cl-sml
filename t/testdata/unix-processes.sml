val p : (TextIO.instream, TextIO.outstream) Unix.proc = Unix.execute ("/bin/cat", ["-n"])
val (i, out) = Unix.streamsOf p
val () = (TextIO.output (out, "one\ntwo\n"); TextIO.closeOut out)
val () = print (TextIO.inputAll i)
val () = print (if OS.Process.isSuccess (Unix.reap p) then "done\n" else "failed\n")
val q : (TextIO.instream, TextIO.outstream) Unix.proc = Unix.executeInEnv ("/bin/sh", ["-c", "echo $A; exit 3"], ["A=b c"])
val () = print (TextIO.inputAll (Unix.textInstreamOf q))
val () = print (case Unix.fromStatus (Unix.reap q) of Unix.W_EXITSTATUS w => Word8.toString w ^ "\n" | _ => "?\n")
val r : (BinIO.instream, BinIO.outstream) Unix.proc = Unix.execute ("cat", [])
val () = let val out = Unix.binOutstreamOf r in BinIO.output (out, Word8Vector.fromList [0w0, 0w200, 0w10, 0w255]); BinIO.closeOut out end
val () = Word8Vector.app (fn w => print (Word8.toString w ^ " ")) (BinIO.inputAll (Unix.binInstreamOf r))
val () = print (if OS.Process.isSuccess (Unix.reap r) then "done\n" else "failed\n")
val s : (TextIO.instream, TextIO.outstream) Unix.proc = Unix.execute ("sleep", ["100"])
val () = (Unix.kill (s, Posix.Signal.term); print (if OS.Process.isSuccess (Unix.reap s) then "ended\n" else "killed\n"))
val () = (Unix.execute ("/no/such", []); print "bad\n") handle OS.SysErr _ => print "no such program\n"
val pid = ClSml.Process.start ("sh", ["-c", "exit 4"], false)
val () = print (case Posix.Process.wait () of (p, Posix.Process.W_EXITSTATUS 0w4) => if p = pid then "ok\n" else "pid\n" | _ => "?\n")
val () = case Posix.Process.fork () of
             NONE => (print "child\n"; Posix.Process.exit 0w7)
           | SOME pid => print (case Posix.Process.waitpid (Posix.Process.W_CHILD pid, []) of
                                    (_, Posix.Process.W_EXITSTATUS 0w7) => "parent\n" | _ => "?\n")
val () = case Posix.Process.fork () of
             NONE => Posix.Process.execp ("sh", ["sh", "-c", "exit 5"])
           | SOME pid => print (case Posix.Process.wait () of
                                    (_, Posix.Process.W_EXITSTATUS 0w5) => "exec\n" | _ => "?\n")
