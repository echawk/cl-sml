(*
 * cl-sml: the parts of SML/NJ's (and MLton's) structure Unsafe that programs
 * use.  Here they are the Basis Library's operations: bounds are checked.
 *)

structure Unsafe =
struct
  structure Vector =
  struct
    val sub = Vector.sub
    fun create (n, l) = Vector.fromList l
  end

  structure Array =
  struct
    val sub = Array.sub
    val update = Array.update
    val create = Array.array
  end

  structure CharVector =
  struct
    type vector = CharVector.vector
    type elem = char
    val sub = CharVector.sub
  end

  structure CharArray =
  struct
    type array = CharArray.array
    type elem = char
    val sub = CharArray.sub
    val update = CharArray.update
    fun create n = CharArray.array (n, #"\000")
  end

  structure Word8Vector =
  struct
    type vector = Word8Vector.vector
    type elem = Word8.word
    val sub = Word8Vector.sub
  end

  structure Word8Array =
  struct
    type array = Word8Array.array
    type elem = Word8.word
    val sub = Word8Array.sub
    val update = Word8Array.update
    fun create n = Word8Array.array (n, 0w0)
  end

  structure Real64Array =
  struct
    type array = RealArray.array
    type elem = real
    val sub = RealArray.sub
    val update = RealArray.update
    fun create n = RealArray.array (n, 0.0)
  end
end
