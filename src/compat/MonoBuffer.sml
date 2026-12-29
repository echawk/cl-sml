(*
 * cl-sml: CharBuffer and Word8Buffer, which SML/NJ and MLton have from the
 * Basis Library proposal 2018-001: sequences that grow at the end.
 *)

signature MONO_BUFFER =
sig
  type buf
  type elem
  type vector
  type slice
  type array
  type array_slice
  val maxLen      : int
  val new         : int -> buf
  val contents    : buf -> vector
  val copy        : {src : buf, dst : array, di : int} -> unit
  val length      : buf -> int
  val sub         : buf * int -> elem
  val clear       : buf -> unit
  val reset       : buf -> unit
  val reserve     : buf * int -> unit
  val add1        : buf * elem -> unit
  val addVec      : buf * vector -> unit
  val addSlice    : buf * slice -> unit
  val addArr      : buf * array -> unit
  val addArrSlice : buf * array_slice -> unit
end

functor ClSmlMonoBufferFn
  (structure A : MONO_ARRAY
   structure AS : MONO_ARRAY_SLICE
   sharing type A.array = AS.array
   sharing type A.elem = AS.elem
   sharing type A.vector = AS.vector
   val vectorLength : A.vector -> int
   val vectorSliceLength : AS.vector_slice -> int
   val zero : A.elem) =
struct
  type elem = A.elem
  type vector = A.vector
  type slice = AS.vector_slice
  type array = A.array
  type array_slice = AS.slice
  datatype buf = Buf of {store : array ref, used : int ref, initial : int}

  val maxLen = A.maxLen
  fun new n =
      if n < 0 orelse n > maxLen then raise Size
      else let val n = if n = 0 then 64 else n
           in Buf {store = ref (A.array (n, zero)), used = ref 0, initial = n} end
  fun contents (Buf {store, used, ...}) = AS.vector (AS.slice (!store, 0, SOME (!used)))
  fun copy {src = Buf {store, used, ...}, dst, di} =
      AS.copy {src = AS.slice (!store, 0, SOME (!used)), dst = dst, di = di}
  fun length (Buf {used, ...}) = !used
  fun sub (Buf {store, used, ...}, i) =
      if i < 0 orelse i >= !used then raise Subscript else A.sub (!store, i)
  fun clear (Buf {used, ...}) = used := 0
  fun reset (Buf {store, used, initial}) = (store := A.array (initial, zero); used := 0)
  fun reserve (Buf {store, used, ...}, n) =
      if n < 0 then raise Size
      else if !used + n <= A.length (!store) then ()
      else let val bigger = A.array (Int.max (!used + n, 2 * A.length (!store)), zero)
           in AS.copy {src = AS.slice (!store, 0, SOME (!used)), dst = bigger, di = 0};
              store := bigger
           end
  fun add (b as Buf {store, used, ...}, n, put) =
      (reserve (b, n); put (!store, !used); used := !used + n)
  fun add1 (b, x) = add (b, 1, fn (a, i) => A.update (a, i, x))
  fun addSlice (b, s) =
      add (b, vectorSliceLength s, fn (a, i) => AS.copyVec {src = s, dst = a, di = i})
  fun addVec (b, v) = add (b, vectorLength v, fn (a, i) => A.copyVec {src = v, dst = a, di = i})
  fun addArr (b, x) = add (b, A.length x, fn (a, i) => A.copy {src = x, dst = a, di = i})
  fun addArrSlice (b, s) = add (b, AS.length s, fn (a, i) => AS.copy {src = s, dst = a, di = i})
end

structure CharBuffer : MONO_BUFFER
  where type elem = char where type vector = CharVector.vector
  where type slice = CharVectorSlice.slice where type array = CharArray.array
  where type array_slice = CharArraySlice.slice =
  ClSmlMonoBufferFn (structure A = CharArray structure AS = CharArraySlice
                     val vectorLength = CharVector.length
                     val vectorSliceLength = CharVectorSlice.length
                     val zero = #"\000")

structure Word8Buffer : MONO_BUFFER
  where type elem = Word8.word where type vector = Word8Vector.vector
  where type slice = Word8VectorSlice.slice where type array = Word8Array.array
  where type array_slice = Word8ArraySlice.slice =
  ClSmlMonoBufferFn (structure A = Word8Array structure AS = Word8ArraySlice
                     val vectorLength = Word8Vector.length
                     val vectorSliceLength = Word8VectorSlice.length
                     val zero = 0w0 : Word8.word)
