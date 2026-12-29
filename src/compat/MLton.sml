(*
 * cl-sml: the parts of MLton's structure MLton that programs use and that
 * the Basis Library can express.  Weak pointers hold on to their values.
 *)

structure MLton =
struct
  val isMLton = false
  val eq = ClSml.pointerEq
  fun share _ = ()
  fun shareAll () = ()

  structure Exn =
  struct
    fun history (_ : exn) : string list = []
    fun addExnMessager (_ : exn -> string option) = ()
  end

  structure GC =
  struct
    fun collect () = ()
    fun pack () = ()
    fun unpack () = ()
    fun setMessages (_ : bool) = ()
  end

  structure Random =
  struct
    local
      val state = ref (0w88172645463325252 : Word64.word)
      infix xorb << >>
      val op xorb = Word64.xorb
      val op << = Word64.<<
      val op >> = Word64.>>
    in
      fun rand () =
          let val x = !state
              val x = x xorb (x << 0w13)
              val x = x xorb (x >> 0w7)
              val x = x xorb (x << 0w17)
          in state := x; Word.fromLarge x end
      fun srand w = state := (if w = 0w0 then 0w88172645463325252 else Word.toLarge w)
      fun seed () = SOME (Word.fromLargeInt (Time.toMicroseconds (Time.now ())))
      val useed = seed
    end
  end

  structure Process =
  struct
    (* Only for programs to load: a process cannot be made. *)
    datatype ('stdin, 'stdout, 'stderr) t = NO_PROCESS
    datatype input = INPUT and output = OUTPUT and none = NO and chain = CHAIN and any = ANY
    structure Param =
    struct
      datatype ('use, 'dir) t = PARAM
      fun file (_ : string) = PARAM
      val null = PARAM and pipe = PARAM and self = PARAM
    end
    structure Child =
    struct
      datatype ('use, 'dir) t = CHILD
      fun textIn (_ : ('a, 'b) t) : TextIO.instream = raise Fail "MLton.Process: not supported"
      fun textOut (_ : ('a, 'b) t) : TextIO.outstream = raise Fail "MLton.Process: not supported"
    end
    fun create (_ : {args : string list, env : string list option, path : string,
                     stderr : ('a, 'b) Param.t, stdin : ('c, 'd) Param.t,
                     stdout : ('e, 'f) Param.t}) : (unit, unit, unit) t =
        raise Fail "MLton.Process.create: not supported"
    fun getStdin (_ : ('a, 'b, 'c) t) : ('a, unit) Child.t = Child.CHILD
    fun getStdout (_ : ('a, 'b, 'c) t) : ('b, unit) Child.t = Child.CHILD
    fun getStderr (_ : ('a, 'b, 'c) t) : ('c, unit) Child.t = Child.CHILD
    fun reap (_ : ('a, 'b, 'c) t) : OS.Process.status =
        raise Fail "MLton.Process: not supported"
  end

  structure Weak =
  struct
    datatype 'a t = Weak of 'a
    fun new x = Weak x
    fun get (Weak x) = SOME x
  end

  structure Cont =
  struct
    type 'a t = 'a -> exn
    fun callcc (f : 'a t -> 'a) : 'a =
        let exception Throw of 'a in f Throw handle Throw x => x end
    fun throw (k : 'a t, x : 'a) : 'b = raise k x
  end
end
