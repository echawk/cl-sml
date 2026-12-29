(*
 * cl-sml: Standard ML Basis Library, functor PrimIO and structures
 * TextPrimIO and BinPrimIO (not part of HaMLet's basis).
 *)

functor PrimIO(structure Vector : MONO_VECTOR
               structure VectorSlice : MONO_VECTOR_SLICE
               structure Array : MONO_ARRAY
               structure ArraySlice : MONO_ARRAY_SLICE
               sharing type Vector.elem = VectorSlice.elem = Array.elem = ArraySlice.elem
               sharing type Vector.vector = VectorSlice.vector = Array.vector = ArraySlice.vector
               sharing type VectorSlice.slice = ArraySlice.vector_slice
               sharing type Array.array = ArraySlice.array
               val someElem : Vector.elem
               eqtype pos
               val compare : pos * pos -> order) :> PRIM_IO
  where type elem = Vector.elem
  where type vector = Vector.vector
  where type vector_slice = VectorSlice.slice
  where type array = Array.array
  where type array_slice = ArraySlice.slice
  where type pos = pos =
struct
  type elem         = Vector.elem
  type vector       = Vector.vector
  type vector_slice = VectorSlice.slice
  type array        = Array.array
  type array_slice  = ArraySlice.slice
  type pos          = pos
  val compare       = compare

  datatype reader =
      RD of {name : string, chunkSize : int,
             readVec : (int -> vector) option,
             readArr : (array_slice -> int) option,
             readVecNB : (int -> vector option) option,
             readArrNB : (array_slice -> int option) option,
             block : (unit -> unit) option,
             canInput : (unit -> bool) option,
             avail : unit -> int option,
             getPos : (unit -> pos) option,
             setPos : (pos -> unit) option,
             endPos : (unit -> pos) option,
             verifyPos : (unit -> pos) option,
             close : unit -> unit,
             ioDesc : OS.IO.iodesc option}
  datatype writer =
      WR of {name : string, chunkSize : int,
             writeVec : (vector_slice -> int) option,
             writeArr : (array_slice -> int) option,
             writeVecNB : (vector_slice -> int option) option,
             writeArrNB : (array_slice -> int option) option,
             block : (unit -> unit) option,
             canOutput : (unit -> bool) option,
             getPos : (unit -> pos) option,
             setPos : (pos -> unit) option,
             endPos : (unit -> pos) option,
             verifyPos : (unit -> pos) option,
             close : unit -> unit,
             ioDesc : OS.IO.iodesc option}

  (* The function f, unless there is one already. *)
  fun orElse(SOME f, _)    = SOME f
    | orElse(NONE, other)  = other ()
  fun map1 f (SOME x)      = SOME(f x)
    | map1 f NONE          = NONE

  (* Reading into a slice by reading a vector, and the other way round. *)
  fun put(slice, v) =
      let val (arr, start, _) = ArraySlice.base slice in
        Array.copyVec {src = v, dst = arr, di = start}; Vector.length v
      end
  fun part(arr, n) = ArraySlice.vector(ArraySlice.slice(arr, 0, SOME n))

  fun augmentReader(RD r) =
      let
        val readVec =
            orElse(#readVec r, fn () =>
            map1 (fn readArr => fn n =>
                    let val arr = Array.array(n, someElem) in
                      part(arr, readArr(ArraySlice.full arr))
                    end) (#readArr r))
        val readArr =
            orElse(#readArr r, fn () =>
            map1 (fn readVec => fn slice => put(slice, readVec(ArraySlice.length slice)))
                 (#readVec r))
        val readVecNB =
            orElse(#readVecNB r, fn () =>
            map1 (fn readArrNB => fn n =>
                    let val arr = Array.array(n, someElem) in
                      map1 (fn k => part(arr, k)) (readArrNB(ArraySlice.full arr))
                    end) (#readArrNB r))
        val readArrNB =
            orElse(#readArrNB r, fn () =>
            map1 (fn readVecNB => fn slice =>
                    map1 (fn v => put(slice, v)) (readVecNB(ArraySlice.length slice)))
                 (#readVecNB r))
        fun waiting (SOME readNB, SOME block) =
            SOME(fn x => let fun loop () = (block (); case readNB x of SOME y => y | NONE => loop ())
                         in case readNB x of SOME y => y | NONE => loop () end)
          | waiting _ = NONE
        fun ready (SOME read, SOME canInput) =
            SOME(fn x => if canInput () then SOME(read x) else NONE)
          | ready _ = NONE
      in
        RD {name = #name r, chunkSize = #chunkSize r,
            readVec = orElse(readVec, fn () => waiting(readVecNB, #block r)),
            readArr = orElse(readArr, fn () => waiting(readArrNB, #block r)),
            readVecNB = orElse(readVecNB, fn () => ready(readVec, #canInput r)),
            readArrNB = orElse(readArrNB, fn () => ready(readArr, #canInput r)),
            block = #block r, canInput = #canInput r, avail = #avail r,
            getPos = #getPos r, setPos = #setPos r, endPos = #endPos r,
            verifyPos = #verifyPos r, close = #close r, ioDesc = #ioDesc r}
      end

  fun augmentWriter(WR w) =
      let
        fun whole write slice = write(VectorSlice.full(ArraySlice.vector slice))
        fun copied write slice =
            let
              val v   = VectorSlice.vector slice
              val arr = Array.array(Vector.length v, someElem)
            in
              Array.copyVec {src = v, dst = arr, di = 0}; write(ArraySlice.full arr)
            end
        val writeVec   = orElse(#writeVec w, fn () => map1 copied (#writeArr w))
        val writeArr   = orElse(#writeArr w, fn () => map1 whole (#writeVec w))
        val writeVecNB = orElse(#writeVecNB w, fn () => map1 copied (#writeArrNB w))
        val writeArrNB = orElse(#writeArrNB w, fn () => map1 whole (#writeVecNB w))
        fun waiting (SOME writeNB, SOME block) =
            SOME(fn x => let fun loop () = (block (); case writeNB x of SOME y => y | NONE => loop ())
                         in case writeNB x of SOME y => y | NONE => loop () end)
          | waiting _ = NONE
        fun ready (SOME write, SOME canOutput) =
            SOME(fn x => if canOutput () then SOME(write x) else NONE)
          | ready _ = NONE
      in
        WR {name = #name w, chunkSize = #chunkSize w,
            writeVec = orElse(writeVec, fn () => waiting(writeVecNB, #block w)),
            writeArr = orElse(writeArr, fn () => waiting(writeArrNB, #block w)),
            writeVecNB = orElse(writeVecNB, fn () => ready(writeVec, #canOutput w)),
            writeArrNB = orElse(writeArrNB, fn () => ready(writeArr, #canOutput w)),
            block = #block w, canOutput = #canOutput w,
            getPos = #getPos w, setPos = #setPos w, endPos = #endPos w,
            verifyPos = #verifyPos w, close = #close w, ioDesc = #ioDesc w}
      end

  fun openVector v =
      let
        val rest   = ref(VectorSlice.full v)
        val closed = ref false
        fun check () = if !closed then raise IO.ClosedStream else ()
        fun take n =
            let
              val () = check ()
              val () = if n < 0 then raise Size else ()
              val k  = Int.min(n, VectorSlice.length(!rest))
              val v  = VectorSlice.vector(VectorSlice.subslice(!rest, 0, SOME k))
            in
              rest := VectorSlice.subslice(!rest, k, NONE); v
            end
      in
        augmentReader(
        RD {name = "<vector>", chunkSize = Int.max(1, Vector.length v),
            readVec = SOME take, readArr = NONE, readVecNB = SOME(SOME o take), readArrNB = NONE,
            block = SOME check, canInput = SOME(fn () => (check (); true)),
            avail = fn () => SOME(VectorSlice.length(!rest)),
            getPos = NONE, setPos = NONE, endPos = NONE, verifyPos = NONE,
            close = fn () => closed := true, ioDesc = NONE})
      end

  fun nullRd () =
      RD {name = "<null>", chunkSize = 1,
          readVec = SOME(fn _ => Vector.fromList nil), readArr = SOME(fn _ => 0),
          readVecNB = SOME(fn _ => SOME(Vector.fromList nil)), readArrNB = SOME(fn _ => SOME 0),
          block = SOME(fn () => ()), canInput = SOME(fn () => true), avail = fn () => SOME 0,
          getPos = NONE, setPos = NONE, endPos = NONE, verifyPos = NONE,
          close = fn () => (), ioDesc = NONE}

  fun nullWr () =
      WR {name = "<null>", chunkSize = 1,
          writeVec = SOME VectorSlice.length, writeArr = SOME ArraySlice.length,
          writeVecNB = SOME(SOME o VectorSlice.length),
          writeArrNB = SOME(SOME o ArraySlice.length),
          block = SOME(fn () => ()), canOutput = SOME(fn () => true),
          getPos = NONE, setPos = NONE, endPos = NONE, verifyPos = NONE,
          close = fn () => (), ioDesc = NONE}
end;

structure TextPrimIO =
  PrimIO(structure Vector      = CharVector
         structure VectorSlice = CharVectorSlice
         structure Array       = CharArray
         structure ArraySlice  = CharArraySlice
         val someElem          = #"\000"
         type pos              = Position.int
         val compare           = Position.compare);

structure BinPrimIO =
  PrimIO(structure Vector      = Word8Vector
         structure VectorSlice = Word8VectorSlice
         structure Array       = Word8Array
         structure ArraySlice  = Word8ArraySlice
         val someElem          = 0w0 : Word8.word
         type pos              = Position.int
         val compare           = Position.compare);
