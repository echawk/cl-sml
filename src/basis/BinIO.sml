(*
 * cl-sml: Standard ML Basis Library, structure BinIO
 * (not part of HaMLet's basis).
 *
 * Note: Incomplete, like TextIO.  Streams are the run time's octet streams.
 *)

structure BinIO :> BIN_IO =
struct
  structure StreamIO =
  struct
    type vector   = Word8Vector.vector
    type elem     = Word8.word
    type instream  = int
    type outstream = int
    type out_pos   = int
    open BinPrimStreams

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
  end

  type vector     = StreamIO.vector
  type elem       = StreamIO.elem
  type instream   = int
  type outstream  = int

  val openIn      = use{b = "BinIO.openIn"} : string -> instream
  val openOut     = use{b = "BinIO.openOut"} : string -> outstream
  val openAppend  = use{b = "BinIO.openAppend"} : string -> outstream
  val closeIn     = use{b = "BinIO.closeIn"} : instream -> unit
  val closeOut    = use{b = "BinIO.closeOut"} : outstream -> unit

  val input       = use{b = "BinIO.input"} : instream -> vector
  val input1      = use{b = "BinIO.input1"} : instream -> elem option
  val inputN      = use{b = "BinIO.inputN"} : instream * int -> vector
  val inputAll    = use{b = "BinIO.inputAll"} : instream -> vector
  val lookahead   = use{b = "BinIO.lookahead"} : instream -> elem option
  val endOfStream = use{b = "BinIO.endOfStream"} : instream -> bool

  val output      = use{b = "BinIO.output"} : outstream * vector -> unit
  val output1     = use{b = "BinIO.output1"} : outstream * elem -> unit
  val flushOut    = use{b = "BinIO.flushOut"} : outstream -> unit

  val canInput     = use{b = "ImperativeIO.canInput"} : instream * int -> int option
  val mkInstream   = use{b = "ImperativeIO.mkInstream"} : StreamIO.instream -> instream
  val getInstream  = use{b = "ImperativeIO.getInstream"} : instream -> StreamIO.instream
  val setInstream  = use{b = "ImperativeIO.setInstream"} : instream * StreamIO.instream -> unit
  val mkOutstream  = use{b = "ImperativeIO.mkOutstream"} : StreamIO.outstream -> outstream
  val getOutstream = use{b = "BinIO.getOutstream"} : outstream -> StreamIO.outstream
  val setOutstream = use{b = "BinIO.setOutstream"} : outstream * StreamIO.outstream -> unit
  fun getPosOut strm       = StreamIO.getPosOut(getOutstream strm)
  fun setPosOut(strm, pos) = setOutstream(strm, StreamIO.setPosOut pos)
end;
