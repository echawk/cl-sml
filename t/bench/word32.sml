(* Word8 and Word32 arithmetic over word arrays (checksums, md5's shape). *)
fun rotl (x : Word32.word, n) = Word32.orb (Word32.<< (x, n), Word32.>> (x, Word.- (0w32, n)));
fun benchmark () =
  let val a = Array.tabulate (4096, fn i => Word32.fromInt (i * 2654435))
      val b = Word8Array.tabulate (4096, fn i => Word8.fromInt i)
      fun loop (i, h : Word32.word) = if i >= 4096 then h
            else loop (i + 1, rotl (Word32.xorb (h, Array.sub (a, i)) * 0w16777619, 0w5) + Word32.fromLarge (Word8.toLarge (Word8Array.sub (b, i))))
      fun go (0, h) = h | go (n, h) = go (n - 1, loop (0, h))
  in Word32.toInt (go (200, 0w2166136261)) end;
