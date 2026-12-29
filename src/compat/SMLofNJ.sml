(*
 * cl-sml: the parts of SML/NJ's structure SMLofNJ that programs use and that
 * the Basis Library can express.
 *
 * - A continuation can be thrown to only while the call of callcc that made
 *   it has not returned.  A handler for every exception in between stops it.
 * - Heap images (exportML, exportFn) are not supported: those raise Fail.
 * - Weak pointers hold on to their values.
 *)

structure SMLofNJ =
struct
  structure Cont =
  struct
    type 'a cont = 'a -> exn
    type 'a control_cont = 'a cont
    fun callcc (f : 'a cont -> 'a) : 'a =
        let exception Throw of 'a in f Throw handle Throw x => x end
    fun throw (k : 'a cont) (x : 'a) : 'b = raise k x
    val capture = callcc
    val escape = throw
  end

  structure IntervalTimer =
  struct
    fun tick () = Time.fromMilliseconds 1
    fun setIntTimer (_ : Time.time option) = ()
  end

  structure Internals =
  struct
    structure GC =
    struct
      fun doGC (_ : int) = ()
      fun messages (_ : bool) = ()
    end
  end

  structure SysInfo =
  struct
    datatype os_kind = UNIX | WIN32 | MACOS | OS2 | BEOS
    fun getOSKind () = UNIX
    fun getOSName () = "Unix"
    fun getOSVersion () = "<unknown>"
    fun getHostArch () = "AMD64"
    fun getTargetArch () = "AMD64"
    fun hasMultiprocessing () = false
  end

  structure Susp =
  struct
    datatype 'a state = Value of 'a | Delayed of unit -> 'a
    type 'a susp = 'a state ref
    fun delay f = ref (Delayed f)
    fun force (s as ref (Value x)) = x
      | force (s as ref (Delayed f)) = let val x = f () in s := Value x; x end
  end

  structure Weak =
  struct
    datatype 'a weak = Weak of 'a
    fun weak x = Weak x
    fun strong (Weak x) = SOME x
  end

  datatype 'a frag = QUOTE of string | ANTIQUOTE of 'a

  fun exportML (_ : string) : bool = raise Fail "SMLofNJ.exportML: not supported"
  fun exportFn (_ : string, _ : string * string list -> OS.Process.status) : unit =
      raise Fail "SMLofNJ.exportFn: not supported"
  fun getCmdName () = CommandLine.name ()
  fun getArgs () = CommandLine.arguments ()
  fun getAllArgs () = CommandLine.name () :: CommandLine.arguments ()
  fun shiftArgs () = ()
  fun exnHistory (_ : exn) : string list = []
end
