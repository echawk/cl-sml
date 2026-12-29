(* Real32, PackReal32 and Real32Array.  The values are those of C floats. *)
structure R = Real32
val expected = ref [
  "0.3 0.10000000149 0.1 0.33333334 0.333333343267",
  "0.34028235E39 0.1E~44 0.11754944E~37 inf 0.31415927E1 0.27182817E1 0.14142135E1",
  "0.16777216E8 0.1677722E8 inf inf 0.0",
  "0.1E1,~0.1E1,inf 0.1E1,~0.10000001E1,0.34028235E39 0.10000001E1,~0.1E1,inf 0.1E1,~0.1E1,0.34028235E39",
  "0.10000001E1 0.99999994 ~0.1E~44 inf 0.0",
  "0.1 0.16777216E8 inf 0.0 0.34028235E39 inf - ~0.0",
  "3F800000 C0200000 00000001 00800000 7F7FFFFF 7F800000 80000000 3DCCCCCD",
  "true",
  "0.10095834E6",
  "0.4",
  "truefalse",
  "0.8 ~3 0.1",
  "sub"]
fun p s = case !expected of
    e :: rest => (expected := rest; if s = e then () else print ("found " ^ s ^ "\nnot   " ^ e ^ "\n"))
  | nil => print "too much\n"
fun e x = R.fmt StringCvt.EXACT x
val a : R.real = 0.1 val b : R.real = 0.2
val _ = p (e (a + b) ^ " " ^ R.toString a ^ " " ^ e a ^ " " ^ e (1.0 / 3.0 : R.real) ^ " " ^ Real.toString (R.toLarge (1.0 / 3.0)))
val _ = p (String.concatWith " " (map e [R.maxFinite, R.minPos, R.minNormalPos, R.posInf, R.Math.pi, R.Math.e, R.Math.sqrt 2.0]))
val _ = p (String.concatWith " " (map e [R.fromInt 16777217, R.fromInt 16777219, R.fromLargeInt (IntInf.pow (2, 128)), R.maxFinite * 2.0, R.minPos / 2.0]))
val big = 1.0 + 1.0E~9
val _ = p (String.concatWith " " (map (fn m => e (R.fromLarge m big) ^ "," ^ e (R.fromLarge m (~big)) ^ "," ^ e (R.fromLarge m 1.0E300)) [IEEEReal.TO_NEAREST, IEEEReal.TO_NEGINF, IEEEReal.TO_POSINF, IEEEReal.TO_ZERO]))
val _ = p (String.concatWith " " (map e [R.nextAfter (1.0, 2.0), R.nextAfter (1.0, 0.0), R.nextAfter (0.0, ~1.0), R.nextAfter (R.maxFinite, R.posInf), R.nextAfter (R.minPos, 0.0)]))
val _ = p (String.concatWith " " (map (fn s => case R.fromString s of SOME x => e x | NONE => "-") ["0.1", "16777217", "1e39", "1e~46", "3.4028235e38", "inf", "x", "~7e~46"]))
fun hex v = Word8Vector.foldr (fn (w, s) => StringCvt.padLeft #"0" 2 (Word8.toString w) ^ s) "" v
val _ = p (String.concatWith " " (map (hex o PackReal32Big.toBytes) [1.0, ~2.5, R.minPos, R.minNormalPos, R.maxFinite, R.posInf, ~0.0, 0.1]))
val _ = p (Bool.toString (List.all (fn x => R.== (PackReal32Little.fromBytes (PackReal32Little.toBytes x), x)) [1.0, ~2.5, R.minPos, R.minNormalPos, R.maxFinite, R.posInf, ~0.0, 0.1, R.minNormalPos - R.minPos]))
fun sum (0, s : R.real) = s | sum (n, s) = sum (n - 1, s + 0.1)
val _ = p (e (sum (1000000, 0.0)))
val v = Real32Array.array (3, 0.1) val () = Real32Array.update (v, 1, 2.0 * Real32Array.sub (v, 0))
val _ = p (e (Real32Array.foldl op+ 0.0 v))
val _ = p (Bool.toString (R.== (0.1, R.fromLarge IEEEReal.TO_NEAREST 0.1)) ^ Bool.toString (Real.== (0.1, R.toLarge 0.1)))
val {man, exp} = R.toManExp 0.1 val _ = p (e man ^ " " ^ Int.toString exp ^ " " ^ e (R.fromManExp {man = man, exp = exp}))
val _ = p (case R.class (R.minNormalPos / 2.0) of IEEEReal.SUBNORMAL => "sub" | _ => "?")
val _ = if null (!expected) then print "done\n" else print "too little\n"
