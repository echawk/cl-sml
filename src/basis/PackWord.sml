(*
 * cl-sml: Standard ML Basis Library, structures PackWord<N>{Big,Little} and
 * PackReal<N>{Big,Little} (not part of HaMLet's basis).
 *)

structure PackBytes =
struct
  (* the I-th element of BYTES bytes, of the LENGTH bytes that sub reads *)
  fun get (sub, length) (bytes, big) i =
      let
        val start = if i < 0 orelse i >= length div bytes then raise Subscript
                    else bytes * i
        fun loop(k, w) =
            if k = bytes then w else
            let val at = if big then start + k else start + bytes - 1 - k in
              loop(k + 1, LargeWord.orb(LargeWord.<<(w, 0w8), Word8.toLarge(sub at)))
            end
      in
        loop(0, LargeWord.fromInt 0)
      end

  fun extend bytes w =
      let val unused = Word.fromInt(64 - 8*bytes) in
        LargeWord.~>>(LargeWord.<<(w, unused), unused)
      end

  fun byte (bytes, big) w k =
      let val shift = if big then bytes - 1 - k else k in
        Word8.fromLarge(LargeWord.>>(w, Word.fromInt(8*shift)))
      end

  fun put (bytes, big) (a, i, w) =
      let
        val start = if i < 0 orelse i >= Word8Array.length a div bytes then raise Subscript
                    else bytes * i
        fun loop k = if k = bytes then () else
                     (Word8Array.update(a, start + k, byte (bytes, big) w k); loop(k + 1))
      in
        loop 0
      end

  fun vector v = (fn i => Word8Vector.sub(v, i), Word8Vector.length v)
  fun array a = (fn i => Word8Array.sub(a, i), Word8Array.length a)

end;

functor PackWordFn(val bytes : int val big : bool) :> PACK_WORD =
struct
  open PackBytes
  val bytesPerElem   = bytes
  val isBigEndian    = big
  fun subVec(v, i)   = get (vector v) (bytes, big) i
  fun subVecX(v, i)  = extend bytes (subVec(v, i))
  fun subArr(a, i)   = get (array a) (bytes, big) i
  fun subArrX(a, i)  = extend bytes (subArr(a, i))
  val update         = put (bytes, big)
end;

functor PackRealFn(type real
                   val bytes : int val big : bool
                   val toBits : real -> LargeWord.word
                   val fromBits : LargeWord.word -> real)
  :> PACK_REAL where type real = real =
struct
  open PackBytes
  type real           = real
  val bytesPerElem    = bytes
  val isBigEndian     = big
  fun toBytes x       = Word8Vector.tabulate(bytes, byte (bytes, big) (toBits x))
  fun subVec(v, i)    = fromBits(get (vector v) (bytes, big) i)
  fun fromBytes v     = subVec(v, 0)
  fun subArr(a, i)    = fromBits(get (array a) (bytes, big) i)
  fun update(a, i, x) = put (bytes, big) (a, i, toBits x)
end;

structure PackWord8Big     = PackWordFn(val bytes = 1 val big = true)
structure PackWord8Little  = PackWordFn(val bytes = 1 val big = false)
structure PackWord16Big    = PackWordFn(val bytes = 2 val big = true)
structure PackWord16Little = PackWordFn(val bytes = 2 val big = false)
structure PackWord32Big    = PackWordFn(val bytes = 4 val big = true)
structure PackWord32Little = PackWordFn(val bytes = 4 val big = false)
structure PackWord64Big    = PackWordFn(val bytes = 8 val big = true)
structure PackWord64Little = PackWordFn(val bytes = 8 val big = false)

local
  structure R64 =
  struct
    type real    = Real.real
    val bytes    = 8
    val toBits   = use{b = "Real.toBits"} : real -> LargeWord.word
    val fromBits = use{b = "Real.fromBits"} : LargeWord.word -> real
  end
  structure R32 =
  struct
    type real    = Real32.real
    val bytes    = 4
    val toBits   = use{b = "Real32.toBits"} : real -> LargeWord.word
    val fromBits = use{b = "Real32.fromBits"} : LargeWord.word -> real
  end
in
  structure PackRealBig      = PackRealFn(open R64 val big = true)
  structure PackRealLittle   = PackRealFn(open R64 val big = false)
  structure PackReal32Big    = PackRealFn(open R32 val big = true)
  structure PackReal32Little = PackRealFn(open R32 val big = false)
end;
structure PackReal64Big    = PackRealBig
structure PackReal64Little = PackRealLittle;
