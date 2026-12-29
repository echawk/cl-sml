(*
 * cl-sml: Standard ML Basis Library, signatures PACK_WORD and PACK_REAL
 * (not part of HaMLet's basis).
 *)

signature PACK_WORD =
sig
  val bytesPerElem : int
  val isBigEndian : bool
  val subVec  : Word8Vector.vector * int -> LargeWord.word
  val subVecX : Word8Vector.vector * int -> LargeWord.word
  val subArr  : Word8Array.array * int -> LargeWord.word
  val subArrX : Word8Array.array * int -> LargeWord.word
  val update  : Word8Array.array * int * LargeWord.word -> unit
end;

signature PACK_REAL =
sig
  type real
  val bytesPerElem : int
  val isBigEndian : bool
  val toBytes   : real -> Word8Vector.vector
  val fromBytes : Word8Vector.vector -> real
  val subVec : Word8Vector.vector * int -> real
  val subArr : Word8Array.array * int -> real
  val update : Word8Array.array * int * real -> unit
end;
