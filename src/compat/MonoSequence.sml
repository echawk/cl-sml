(*
 * cl-sml: Word8VectorSlice and CharVectorSlice with the functions that the
 * Basis Library proposal 2018-002 adds and the SML/NJ Library uses.
 *)

functor ClSmlSliceFn (S : MONO_VECTOR_SLICE) =
struct
  fun triml n s = if n < 0 then raise Subscript
                  else S.subslice (s, Int.min (n, S.length s), NONE)
  fun trimr n s = if n < 0 then raise Subscript
                  else S.subslice (s, 0, SOME (Int.max (S.length s - n, 0)))
  fun splitAt (s, i) = (S.subslice (s, 0, SOME i), S.subslice (s, i, NONE))
  fun getVec (s, n) =
      if n > S.length s then NONE
      else let val (a, b) = splitAt (s, n) in SOME (S.vector a, b) end
end

structure Word8VectorSlice =
struct
  local structure Extra = ClSmlSliceFn (Word8VectorSlice) in open Extra end
  open Word8VectorSlice
end

structure CharVectorSlice =
struct
  local structure Extra = ClSmlSliceFn (CharVectorSlice) in open Extra end
  open CharVectorSlice
end
