(*
 * cl-sml: Standard ML Basis Library, the optional monomorphic vectors,
 * arrays, slices and two-dimensional arrays (not part of HaMLet's basis).
 *
 * Note: T vectors and arrays are the polymorphic ones at type T; the
 *   two-dimensional ones are not, so that they can all be compared with =.
 *)

structure BoolVector : MONO_VECTOR
  where type elem   = bool
  where type vector = bool vector =
struct
  open Vector

  type elem   = bool
  type vector = elem vector
end;

structure BoolArray : MONO_ARRAY
  where type vector = BoolVector.vector
  where type elem   = bool =
struct
  open Array

  type elem   = bool
  type vector = BoolVector.vector
  type array  = elem array
end;

structure BoolVectorSlice : MONO_VECTOR_SLICE
  where type vector = BoolVector.vector
  where type elem   = bool =
struct
  open VectorSlice

  type elem   = bool
  type vector = BoolVector.vector
  type slice  = elem VectorSlice.slice
end;

structure BoolArraySlice : MONO_ARRAY_SLICE
  where type vector       = BoolVector.vector
  where type vector_slice = BoolVectorSlice.slice
  where type array        = BoolArray.array
  where type elem         = bool =
struct
  open ArraySlice

  type elem         = bool
  type vector       = BoolVector.vector
  type vector_slice = BoolVectorSlice.slice
  type array        = BoolArray.array
  type slice        = elem ArraySlice.slice
end;

structure BoolArray2 :> MONO_ARRAY2
  where type elem   = bool
  where type vector = BoolVector.vector =
struct
  open Array2Rep

  type elem   = bool
  type vector = BoolVector.vector
  type array  = elem array
  type region = elem region
end;

structure IntVector : MONO_VECTOR
  where type elem   = int
  where type vector = int vector =
struct
  open Vector

  type elem   = int
  type vector = elem vector
end;

structure IntArray : MONO_ARRAY
  where type vector = IntVector.vector
  where type elem   = int =
struct
  open Array

  type elem   = int
  type vector = IntVector.vector
  type array  = elem array
end;

structure IntVectorSlice : MONO_VECTOR_SLICE
  where type vector = IntVector.vector
  where type elem   = int =
struct
  open VectorSlice

  type elem   = int
  type vector = IntVector.vector
  type slice  = elem VectorSlice.slice
end;

structure IntArraySlice : MONO_ARRAY_SLICE
  where type vector       = IntVector.vector
  where type vector_slice = IntVectorSlice.slice
  where type array        = IntArray.array
  where type elem         = int =
struct
  open ArraySlice

  type elem         = int
  type vector       = IntVector.vector
  type vector_slice = IntVectorSlice.slice
  type array        = IntArray.array
  type slice        = elem ArraySlice.slice
end;

structure IntArray2 :> MONO_ARRAY2
  where type elem   = int
  where type vector = IntVector.vector =
struct
  open Array2Rep

  type elem   = int
  type vector = IntVector.vector
  type array  = elem array
  type region = elem region
end;

structure Int32Vector : MONO_VECTOR
  where type elem   = Int32.int
  where type vector = Int32.int vector =
struct
  open Vector

  type elem   = Int32.int
  type vector = elem vector
end;

structure Int32Array : MONO_ARRAY
  where type vector = Int32Vector.vector
  where type elem   = Int32.int =
struct
  open Array

  type elem   = Int32.int
  type vector = Int32Vector.vector
  type array  = elem array
end;

structure Int32VectorSlice : MONO_VECTOR_SLICE
  where type vector = Int32Vector.vector
  where type elem   = Int32.int =
struct
  open VectorSlice

  type elem   = Int32.int
  type vector = Int32Vector.vector
  type slice  = elem VectorSlice.slice
end;

structure Int32ArraySlice : MONO_ARRAY_SLICE
  where type vector       = Int32Vector.vector
  where type vector_slice = Int32VectorSlice.slice
  where type array        = Int32Array.array
  where type elem         = Int32.int =
struct
  open ArraySlice

  type elem         = Int32.int
  type vector       = Int32Vector.vector
  type vector_slice = Int32VectorSlice.slice
  type array        = Int32Array.array
  type slice        = elem ArraySlice.slice
end;

structure Int32Array2 :> MONO_ARRAY2
  where type elem   = Int32.int
  where type vector = Int32Vector.vector =
struct
  open Array2Rep

  type elem   = Int32.int
  type vector = Int32Vector.vector
  type array  = elem array
  type region = elem region
end;

structure Int64Vector : MONO_VECTOR
  where type elem   = Int64.int
  where type vector = Int64.int vector =
struct
  open Vector

  type elem   = Int64.int
  type vector = elem vector
end;

structure Int64Array : MONO_ARRAY
  where type vector = Int64Vector.vector
  where type elem   = Int64.int =
struct
  open Array

  type elem   = Int64.int
  type vector = Int64Vector.vector
  type array  = elem array
end;

structure Int64VectorSlice : MONO_VECTOR_SLICE
  where type vector = Int64Vector.vector
  where type elem   = Int64.int =
struct
  open VectorSlice

  type elem   = Int64.int
  type vector = Int64Vector.vector
  type slice  = elem VectorSlice.slice
end;

structure Int64ArraySlice : MONO_ARRAY_SLICE
  where type vector       = Int64Vector.vector
  where type vector_slice = Int64VectorSlice.slice
  where type array        = Int64Array.array
  where type elem         = Int64.int =
struct
  open ArraySlice

  type elem         = Int64.int
  type vector       = Int64Vector.vector
  type vector_slice = Int64VectorSlice.slice
  type array        = Int64Array.array
  type slice        = elem ArraySlice.slice
end;

structure Int64Array2 :> MONO_ARRAY2
  where type elem   = Int64.int
  where type vector = Int64Vector.vector =
struct
  open Array2Rep

  type elem   = Int64.int
  type vector = Int64Vector.vector
  type array  = elem array
  type region = elem region
end;

structure LargeIntVector : MONO_VECTOR
  where type elem   = LargeInt.int
  where type vector = LargeInt.int vector =
struct
  open Vector

  type elem   = LargeInt.int
  type vector = elem vector
end;

structure LargeIntArray : MONO_ARRAY
  where type vector = LargeIntVector.vector
  where type elem   = LargeInt.int =
struct
  open Array

  type elem   = LargeInt.int
  type vector = LargeIntVector.vector
  type array  = elem array
end;

structure LargeIntVectorSlice : MONO_VECTOR_SLICE
  where type vector = LargeIntVector.vector
  where type elem   = LargeInt.int =
struct
  open VectorSlice

  type elem   = LargeInt.int
  type vector = LargeIntVector.vector
  type slice  = elem VectorSlice.slice
end;

structure LargeIntArraySlice : MONO_ARRAY_SLICE
  where type vector       = LargeIntVector.vector
  where type vector_slice = LargeIntVectorSlice.slice
  where type array        = LargeIntArray.array
  where type elem         = LargeInt.int =
struct
  open ArraySlice

  type elem         = LargeInt.int
  type vector       = LargeIntVector.vector
  type vector_slice = LargeIntVectorSlice.slice
  type array        = LargeIntArray.array
  type slice        = elem ArraySlice.slice
end;

structure LargeIntArray2 :> MONO_ARRAY2
  where type elem   = LargeInt.int
  where type vector = LargeIntVector.vector =
struct
  open Array2Rep

  type elem   = LargeInt.int
  type vector = LargeIntVector.vector
  type array  = elem array
  type region = elem region
end;

structure WordVector : MONO_VECTOR
  where type elem   = word
  where type vector = word vector =
struct
  open Vector

  type elem   = word
  type vector = elem vector
end;

structure WordArray : MONO_ARRAY
  where type vector = WordVector.vector
  where type elem   = word =
struct
  open Array

  type elem   = word
  type vector = WordVector.vector
  type array  = elem array
end;

structure WordVectorSlice : MONO_VECTOR_SLICE
  where type vector = WordVector.vector
  where type elem   = word =
struct
  open VectorSlice

  type elem   = word
  type vector = WordVector.vector
  type slice  = elem VectorSlice.slice
end;

structure WordArraySlice : MONO_ARRAY_SLICE
  where type vector       = WordVector.vector
  where type vector_slice = WordVectorSlice.slice
  where type array        = WordArray.array
  where type elem         = word =
struct
  open ArraySlice

  type elem         = word
  type vector       = WordVector.vector
  type vector_slice = WordVectorSlice.slice
  type array        = WordArray.array
  type slice        = elem ArraySlice.slice
end;

structure WordArray2 :> MONO_ARRAY2
  where type elem   = word
  where type vector = WordVector.vector =
struct
  open Array2Rep

  type elem   = word
  type vector = WordVector.vector
  type array  = elem array
  type region = elem region
end;

structure Word16Vector : MONO_VECTOR
  where type elem   = Word16.word
  where type vector = Word16.word vector =
struct
  open Vector

  type elem   = Word16.word
  type vector = elem vector
end;

structure Word16Array : MONO_ARRAY
  where type vector = Word16Vector.vector
  where type elem   = Word16.word =
struct
  open Array

  type elem   = Word16.word
  type vector = Word16Vector.vector
  type array  = elem array
end;

structure Word16VectorSlice : MONO_VECTOR_SLICE
  where type vector = Word16Vector.vector
  where type elem   = Word16.word =
struct
  open VectorSlice

  type elem   = Word16.word
  type vector = Word16Vector.vector
  type slice  = elem VectorSlice.slice
end;

structure Word16ArraySlice : MONO_ARRAY_SLICE
  where type vector       = Word16Vector.vector
  where type vector_slice = Word16VectorSlice.slice
  where type array        = Word16Array.array
  where type elem         = Word16.word =
struct
  open ArraySlice

  type elem         = Word16.word
  type vector       = Word16Vector.vector
  type vector_slice = Word16VectorSlice.slice
  type array        = Word16Array.array
  type slice        = elem ArraySlice.slice
end;

structure Word16Array2 :> MONO_ARRAY2
  where type elem   = Word16.word
  where type vector = Word16Vector.vector =
struct
  open Array2Rep

  type elem   = Word16.word
  type vector = Word16Vector.vector
  type array  = elem array
  type region = elem region
end;

structure Word32Vector : MONO_VECTOR
  where type elem   = Word32.word
  where type vector = Word32.word vector =
struct
  open Vector

  type elem   = Word32.word
  type vector = elem vector
end;

structure Word32Array : MONO_ARRAY
  where type vector = Word32Vector.vector
  where type elem   = Word32.word =
struct
  open Array

  type elem   = Word32.word
  type vector = Word32Vector.vector
  type array  = elem array
end;

structure Word32VectorSlice : MONO_VECTOR_SLICE
  where type vector = Word32Vector.vector
  where type elem   = Word32.word =
struct
  open VectorSlice

  type elem   = Word32.word
  type vector = Word32Vector.vector
  type slice  = elem VectorSlice.slice
end;

structure Word32ArraySlice : MONO_ARRAY_SLICE
  where type vector       = Word32Vector.vector
  where type vector_slice = Word32VectorSlice.slice
  where type array        = Word32Array.array
  where type elem         = Word32.word =
struct
  open ArraySlice

  type elem         = Word32.word
  type vector       = Word32Vector.vector
  type vector_slice = Word32VectorSlice.slice
  type array        = Word32Array.array
  type slice        = elem ArraySlice.slice
end;

structure Word32Array2 :> MONO_ARRAY2
  where type elem   = Word32.word
  where type vector = Word32Vector.vector =
struct
  open Array2Rep

  type elem   = Word32.word
  type vector = Word32Vector.vector
  type array  = elem array
  type region = elem region
end;

structure Word64Vector : MONO_VECTOR
  where type elem   = Word64.word
  where type vector = Word64.word vector =
struct
  open Vector

  type elem   = Word64.word
  type vector = elem vector
end;

structure Word64Array : MONO_ARRAY
  where type vector = Word64Vector.vector
  where type elem   = Word64.word =
struct
  open Array

  type elem   = Word64.word
  type vector = Word64Vector.vector
  type array  = elem array
end;

structure Word64VectorSlice : MONO_VECTOR_SLICE
  where type vector = Word64Vector.vector
  where type elem   = Word64.word =
struct
  open VectorSlice

  type elem   = Word64.word
  type vector = Word64Vector.vector
  type slice  = elem VectorSlice.slice
end;

structure Word64ArraySlice : MONO_ARRAY_SLICE
  where type vector       = Word64Vector.vector
  where type vector_slice = Word64VectorSlice.slice
  where type array        = Word64Array.array
  where type elem         = Word64.word =
struct
  open ArraySlice

  type elem         = Word64.word
  type vector       = Word64Vector.vector
  type vector_slice = Word64VectorSlice.slice
  type array        = Word64Array.array
  type slice        = elem ArraySlice.slice
end;

structure Word64Array2 :> MONO_ARRAY2
  where type elem   = Word64.word
  where type vector = Word64Vector.vector =
struct
  open Array2Rep

  type elem   = Word64.word
  type vector = Word64Vector.vector
  type array  = elem array
  type region = elem region
end;

structure RealVectorSlice : MONO_VECTOR_SLICE
  where type vector = RealVector.vector
  where type elem   = real =
struct
  open VectorSlice

  type elem   = real
  type vector = RealVector.vector
  type slice  = elem VectorSlice.slice
end;

structure RealArraySlice : MONO_ARRAY_SLICE
  where type vector       = RealVector.vector
  where type vector_slice = RealVectorSlice.slice
  where type array        = RealArray.array
  where type elem         = real =
struct
  open ArraySlice

  type elem         = real
  type vector       = RealVector.vector
  type vector_slice = RealVectorSlice.slice
  type array        = RealArray.array
  type slice        = elem ArraySlice.slice
end;

structure RealArray2 :> MONO_ARRAY2
  where type elem   = real
  where type vector = RealVector.vector =
struct
  open Array2Rep

  type elem   = real
  type vector = RealVector.vector
  type array  = elem array
  type region = elem region
end;

structure CharArray2 :> MONO_ARRAY2
  where type elem   = char
  where type vector = CharVector.vector =
struct
  open Array2Rep

  type elem   = char
  type vector = CharVector.vector
  type array  = elem array
  type region = elem region

  fun row x    = CharVector.fromList(Vector.foldr op:: nil (Array2Rep.row x))
  fun column x = CharVector.fromList(Vector.foldr op:: nil (Array2Rep.column x))
end;

structure Word8Array2 :> MONO_ARRAY2
  where type elem   = Word8.word
  where type vector = Word8Vector.vector =
struct
  open Array2Rep

  type elem   = Word8.word
  type vector = Word8Vector.vector
  type array  = elem array
  type region = elem region
end;

structure Real32Vector : MONO_VECTOR
  where type elem   = Real32.real
  where type vector = Real32.real vector =
struct
  open Vector

  type elem   = Real32.real
  type vector = elem vector
end;

structure Real32Array : MONO_ARRAY
  where type vector = Real32Vector.vector
  where type elem   = Real32.real =
struct
  open Array

  type elem   = Real32.real
  type vector = Real32Vector.vector
  type array  = elem array
end;

structure Real32VectorSlice : MONO_VECTOR_SLICE
  where type vector = Real32Vector.vector
  where type elem   = Real32.real =
struct
  open VectorSlice

  type elem   = Real32.real
  type vector = Real32Vector.vector
  type slice  = elem VectorSlice.slice
end;

structure Real32ArraySlice : MONO_ARRAY_SLICE
  where type vector       = Real32Vector.vector
  where type vector_slice = Real32VectorSlice.slice
  where type array        = Real32Array.array
  where type elem         = Real32.real =
struct
  open ArraySlice

  type elem         = Real32.real
  type vector       = Real32Vector.vector
  type vector_slice = Real32VectorSlice.slice
  type array        = Real32Array.array
  type slice        = elem ArraySlice.slice
end;

structure Real32Array2 :> MONO_ARRAY2
  where type elem   = Real32.real
  where type vector = Real32Vector.vector =
struct
  open Array2Rep

  type elem   = Real32.real
  type vector = Real32Vector.vector
  type array  = elem array
  type region = elem region
end;

(* Other names for the same *)
structure FixedInt = Int64;
structure Real64 = Real;
structure LargeWordVector = Word64Vector;
structure LargeWordVectorSlice = Word64VectorSlice;
structure LargeWordArray = Word64Array;
structure LargeWordArraySlice = Word64ArraySlice;
structure LargeWordArray2 = Word64Array2;
structure LargeRealVector = RealVector;
structure LargeRealVectorSlice = RealVectorSlice;
structure LargeRealArray = RealArray;
structure LargeRealArraySlice = RealArraySlice;
structure LargeRealArray2 = RealArray2;
structure Real64Vector = RealVector;
structure Real64VectorSlice = RealVectorSlice;
structure Real64Array = RealArray;
structure Real64ArraySlice = RealArraySlice;
structure Real64Array2 = RealArray2;
