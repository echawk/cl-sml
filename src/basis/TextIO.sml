(*
 * (c) Andreas Rossberg 2001-2025
 *
 * Standard ML Basis Library
 *
 * Note: Incomplete.
 *)

structure TextIO :> TEXT_IO =
struct
  structure StreamIO : TEXT_STREAM_IO =
  struct
    type vector   = CharVector.vector
    type elem     = Char.char
    type instream  = int
    type outstream = int
    type out_pos   = int
    open TextPrimStreams

    val input       = use{b = "StreamIO.input"} : instream -> vector * instream
    val input1      = use{b = "StreamIO.input1"} : instream -> (elem * instream) option
    val inputN      = use{b = "StreamIO.inputN"} : instream * int -> vector * instream
    val inputAll    = use{b = "StreamIO.inputAll"} : instream -> vector * instream
    val canInput    = use{b = "StreamIO.canInput"} : instream * int -> int option
    val closeIn     = use{b = "StreamIO.closeIn"} : instream -> unit
    val endOfStream = use{b = "StreamIO.endOfStream"} : instream -> bool

    val output      = use{b = "StreamIO.output"} : outstream * vector -> unit
    val output1     = use{b = "StreamIO.output1"} : outstream * elem -> unit
    val flushOut    = use{b = "StreamIO.flushOut"} : outstream -> unit
    val closeOut    = use{b = "StreamIO.closeOut"} : outstream -> unit

    val setMode     = use{b = "StreamIO.setBufferMode"} : outstream * int -> unit
    val getMode     = use{b = "StreamIO.getBufferMode"} : outstream -> int
    fun setBufferMode(f, mode) =
        setMode(f, case mode of IO.NO_BUF => 0 | IO.LINE_BUF => 1 | IO.BLOCK_BUF => 2)
    fun getBufferMode f =
        case getMode f of 0 => IO.NO_BUF | 1 => IO.LINE_BUF | _ => IO.BLOCK_BUF

    val getPosOut   = use{b = "StreamIO.getPosOut"} : outstream -> out_pos
    val setPosOut   = use{b = "StreamIO.setPosOut"} : out_pos -> outstream

    val inputLine   = use{b = "StreamIO.inputLine"} : instream -> (string * instream) option
    fun outputSubstr(f, ss) = output(f, Substring.string ss)
  end

  type vector     = StreamIO.vector
  type elem       = StreamIO.elem
  type instream   = int
  type outstream  = int

  val stdIn       = use{b = "TextIO.stdIn"} () : instream
  val stdOut      = use{b = "TextIO.stdOut"} () : outstream
  val stdErr      = use{b = "TextIO.stdErr"} () : outstream

  val openIn      = use{b = "TextIO.openIn"} : string -> instream
  val openOut     = use{b = "TextIO.openOut"} : string -> outstream
  val openAppend  = use{b = "TextIO.openAppend"} : string -> outstream
  val closeIn     = use{b = "TextIO.closeIn"} : instream -> unit
  val closeOut    = use{b = "TextIO.closeOut"} : outstream -> unit

  val input       = use{b = "TextIO.input"} : instream -> vector
  val input1      = use{b = "TextIO.input1"} : instream -> elem option
  val inputN      = use{b = "TextIO.inputN"} : instream * int -> vector
  val inputAll    = use{b = "TextIO.inputAll"} : instream -> vector
  val inputLine   = use{b = "TextIO.inputLine"} : instream -> string option
  val lookahead   = use{b = "TextIO.lookahead"} : instream -> elem option
  val openString  = use{b = "TextIO.openString"} : string -> instream
  val endOfStream = use{b = "TextIO.endOfStream"} : instream -> bool

  val output      = use{b = "TextIO.output"} : outstream * vector -> unit
  val output1     = use{b = "TextIO.output1"} : outstream * elem -> unit
  val flushOut    = use{b = "TextIO.flushOut"} : outstream -> unit

  val canInput     = use{b = "ImperativeIO.canInput"} : instream * int -> int option
  val mkInstream   = use{b = "ImperativeIO.mkInstream"} : StreamIO.instream -> instream
  val getInstream  = use{b = "ImperativeIO.getInstream"} : instream -> StreamIO.instream
  val setInstream  = use{b = "ImperativeIO.setInstream"} : instream * StreamIO.instream -> unit
  val mkOutstream  = use{b = "ImperativeIO.mkOutstream"} : StreamIO.outstream -> outstream
  val getOutstream = use{b = "TextIO.getOutstream"} : outstream -> StreamIO.outstream
  val setOutstream = use{b = "TextIO.setOutstream"} : outstream * StreamIO.outstream -> unit
  fun getPosOut strm       = StreamIO.getPosOut(getOutstream strm)
  fun setPosOut(strm, pos) = setOutstream(strm, StreamIO.setPosOut pos)

  fun print s     = (output(stdOut, s); flushOut stdOut)

  fun outputSubstr(os, ss) = output(os, Substring.string ss)

  fun scanStream scanFn strm  =
      let
        val instrm = getInstream strm
      in
        case (scanFn StreamIO.input1 instrm) of
          NONE => NONE
        | SOME(v, instrm') => ( setInstream (strm, instrm'); SOME v )
      end
end;
