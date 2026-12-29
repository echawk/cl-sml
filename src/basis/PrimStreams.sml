(*
 * cl-sml: what StreamIO does with the readers and writers of PrimIO, for
 * TextIO and BinIO (not part of HaMLet's basis, nor of the Basis Library).
 *
 * Note:
 * - The streams are the run time's (src/streams.lisp); a position is a
 *   number of elements, and ~1 stands for one that is not known.
 *)

functor PrimStreams(structure PrimIO : PRIM_IO where type pos = Position.int
                    val length : PrimIO.vector -> int
                    val full : PrimIO.vector -> PrimIO.vector_slice
                    val rest : PrimIO.vector_slice * int -> PrimIO.vector_slice
                    val sliceLength : PrimIO.vector_slice -> int
                    val vector : PrimIO.vector_slice -> PrimIO.vector
                    val fromWriter : PrimIO.writer * string * (PrimIO.vector -> unit)
                                     * (unit -> unit) * (unit -> Position.int)
                                     * (Position.int -> unit) * int * int -> int) =
struct
  local
    open PrimIO
    fun position NONE ()       = ~1
      | position (SOME get) () = get ()
    fun known f = if f () < 0 then NONE else SOME f

    val fromReader  = use{b = "StreamIO.fromReader"}
                    : reader * string * (unit -> vector) * (unit -> bool) * (unit -> unit)
                      * (unit -> Position.int) * vector -> int
    val takeReader  = use{b = "StreamIO.takeReader"} : int -> reader option * vector
    val nameIn      = use{b = "StreamIO.nameIn"} : int -> string
    val rawRead     = use{b = "StreamIO.rawRead"} : int * int -> vector
    val rawReady    = use{b = "StreamIO.rawReady"} : int -> bool
    val rawCloseIn  = use{b = "StreamIO.rawCloseIn"} : int -> unit
    val rawPosIn    = use{b = "StreamIO.rawPosIn"} : int -> Position.int
    val rawSetPosIn = use{b = "StreamIO.rawSetPosIn"} : int * Position.int -> unit
    val rawEndIn    = use{b = "StreamIO.rawEndIn"} : int -> Position.int

    val takeWriter   = use{b = "StreamIO.takeWriter"} : int -> writer option
    val nameOut      = use{b = "StreamIO.nameOut"} : int -> string
    val output       = use{b = "StreamIO.output"} : int * vector -> unit
    val flushOut     = use{b = "StreamIO.flushOut"} : int -> unit
    val closeOut     = use{b = "StreamIO.closeOut"} : int -> unit
    val rawPosOut    = use{b = "StreamIO.rawPosOut"} : int -> Position.int
    val rawSetPosOut = use{b = "StreamIO.rawSetPosOut"} : int * Position.int -> unit
    val rawEndOut    = use{b = "StreamIO.rawEndOut"} : int -> Position.int

    fun failed(name, function, cause) =
        raise IO.Io {name = name, function = function, cause = cause}
  in
    type reader = reader
    type writer = writer
    type pos    = pos

    fun mkInstream(reader, v) =
        let
          val RD {name, chunkSize, readVec, canInput, close, getPos, ...} = augmentReader reader
          fun read () =
              case readVec of
                NONE   => failed(name, "input", IO.BlockingNotSupported)
              | SOME f => f chunkSize handle e => failed(name, "input", e)
          fun ready () = case canInput of NONE => true | SOME f => f ()
          fun closeIn () = close () handle e => failed(name, "closeIn", e)
        in
          fromReader(reader, name, read, ready, closeIn, position getPos, v)
        end

    (* The reader of a stream that openIn made reads the same file. *)
    fun getReader f =
        case takeReader f of
          (SOME reader, v) => (reader, v)
        | (NONE, v)        =>
          let
            fun readVec n = if n < 0 then raise Size else rawRead(f, n)
            fun ready () = rawReady f
            val getPos = known (fn () => rawPosIn f)
            val endPos = known (fn () => rawEndIn f)
          in
            (augmentReader(
             RD {name = nameIn f, chunkSize = 4096,
                 readVec = SOME readVec, readArr = NONE, readVecNB = NONE, readArrNB = NONE,
                 block = NONE, canInput = SOME ready,
                 avail = fn () => (case (getPos, endPos) of
                                     (SOME here, SOME last) => SOME(Position.toInt(last () - here ()))
                                   | _                      => NONE),
                 getPos = getPos, verifyPos = getPos, endPos = endPos,
                 setPos = Option.map (fn _ => fn p => rawSetPosIn(f, p)) getPos,
                 close = fn () => rawCloseIn f, ioDesc = NONE}), v)
          end

    val filePosIn = use{b = "StreamIO.filePosIn"} : int -> pos

    fun mkOutstream(writer, mode) =
        let
          val WR {name, chunkSize, writeVec, close, getPos, setPos, ...} = augmentWriter writer
          fun writeAll slice =
              if sliceLength slice = 0 then () else
              case writeVec of
                NONE       => failed(name, "output", IO.BlockingNotSupported)
              | SOME write => writeAll(rest(slice, write slice handle e => failed(name, "output", e)))
          fun closeOut () = close () handle e => failed(name, "closeOut", e)
          fun moveTo p =
              case setPos of
                NONE   => failed(name, "setPosOut", IO.RandomAccessNotSupported)
              | SOME f => f p
        in
          fromWriter(writer, name, fn v => writeAll(full v), closeOut, position getPos, moveTo,
                     chunkSize, case mode of IO.NO_BUF => 0 | IO.LINE_BUF => 1 | IO.BLOCK_BUF => 2)
        end

    fun getWriter f =
        let
          val mode = case (use{b = "StreamIO.getBufferMode"} : int -> int) f of
                       0 => IO.NO_BUF | 1 => IO.LINE_BUF | _ => IO.BLOCK_BUF
        in
          case takeWriter f of
            SOME writer => (writer, mode)
          | NONE        =>
            let
              val getPos = known (fn () => (flushOut f; rawPosOut f))
              val endPos = known (fn () => rawEndOut f)
              fun writeVec slice = (output(f, vector slice); flushOut f; sliceLength slice)
            in
              (augmentWriter(
               WR {name = nameOut f, chunkSize = 4096,
                   writeVec = SOME writeVec, writeArr = NONE, writeVecNB = NONE, writeArrNB = NONE,
                   block = NONE, canOutput = SOME(fn () => true),
                   getPos = getPos, verifyPos = getPos, endPos = endPos,
                   setPos = Option.map (fn _ => fn p => rawSetPosOut(f, p)) getPos,
                   close = fn () => closeOut f, ioDesc = NONE}), mode)
            end
        end

    val filePosOut = use{b = "StreamIO.filePosOut"} : int -> pos
  end
end;

structure TextPrimStreams =
  PrimStreams(structure PrimIO   = TextPrimIO
              val length         = CharVector.length
              val full           = CharVectorSlice.full
              fun rest(slice, n) = CharVectorSlice.subslice(slice, n, NONE)
              val sliceLength    = CharVectorSlice.length
              val vector         = CharVectorSlice.vector
              val fromWriter     = use{b = "TextStreamIO.fromWriter"}
                                 : PrimIO.writer * string * (PrimIO.vector -> unit)
                                   * (unit -> unit) * (unit -> Position.int)
                                   * (Position.int -> unit) * int * int -> int);

structure BinPrimStreams =
  PrimStreams(structure PrimIO   = BinPrimIO
              val length         = Word8Vector.length
              val full           = Word8VectorSlice.full
              fun rest(slice, n) = Word8VectorSlice.subslice(slice, n, NONE)
              val sliceLength    = Word8VectorSlice.length
              val vector         = Word8VectorSlice.vector
              val fromWriter     = use{b = "BinStreamIO.fromWriter"}
                                 : PrimIO.writer * string * (PrimIO.vector -> unit)
                                   * (unit -> unit) * (unit -> Position.int)
                                   * (Position.int -> unit) * int * int -> int);
