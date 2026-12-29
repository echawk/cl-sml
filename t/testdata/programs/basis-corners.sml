(* Corners of the Basis Library that cl-sml once had wrong, most of them found
 * by the test suites of MLton and the ML Kit.  Prints only what is wrong. *)
fun p name b = if b () handle _ => false then () else print (name ^ "\n");
fun raisesSize f = (f (); false) handle Size => true;
fun raisesSubscript f = (f (); false) handle Subscript => true;

val () = p "Math.e" (fn () => Real.abs (Math.e - 2.718281828459045) < 1E~15);
val () = p "Real.fromDecimal, NaN" (fn () =>
  let fun nan s = valOf (Real.fromDecimal {class = IEEEReal.NAN, sign = s, digits = [], exp = 0})
  in Real.signBit (nan true) andalso not (Real.signBit (nan false)) end);
val () = p "Real.fromString rounds as told" (fn () =>
  let fun at m = (IEEEReal.setRoundingMode m; valOf (Real.fromString "~0.1")
                    before IEEEReal.setRoundingMode IEEEReal.TO_NEAREST)
      val (down, up) = (at IEEEReal.TO_NEGINF, at IEEEReal.TO_POSINF)
  in down < up andalso Real.== (Real.nextAfter (down, 0.0), up)
     andalso Real.== (at IEEEReal.TO_ZERO, up) end);

(* In hexadecimal 0w is no prefix, only 0wx. *)
fun rest (SOME (_, s)) = Substring.string s | rest NONE = "none";
val () = p "Word.scan" (fn () =>
  rest (Word.scan StringCvt.HEX Substring.getc (Substring.full "0w1")) = "w1" andalso
  rest (Word.scan StringCvt.DEC Substring.getc (Substring.full "0w1z")) = "z" andalso
  rest (Word32.scan StringCvt.HEX Substring.getc (Substring.full "0w1")) = "w1" andalso
  rest (Word32.scan StringCvt.HEX Substring.getc (Substring.full "0wx1z")) = "z");
val () = p "wordSize" (fn () =>
  [Word8.wordSize, Word16.wordSize, Word31.wordSize, Word32.wordSize, Word63.wordSize, Word64.wordSize]
  = [8, 16, 31, 32, 63, 64]);

val () = p "mkRelative" (fn () =>
  let fun r (a, b) = OS.Path.mkRelative {path = a, relativeTo = b}
  in map r [("/", "/"), ("/", "/."), ("/", "/a"), ("/a", "/"), ("/a/b", "/a/c/")]
     = [".", ".", "..", "a", "../b"] end);
val () = p "joinDirFile" (fn () =>
  let fun j (d, f) = OS.Path.joinDirFile {dir = d, file = f}
  in map j [("/", "b"), ("/", ""), ("", ""), ("", "b"), ("/a", "b"), ("/a", "")]
     = ["/b", "/", "", "b", "/a/b", "/a/"] end);

val () = p "triml, trimr" (fn () => raisesSubscript (fn () => Substring.triml ~1)
                                    andalso raisesSubscript (fn () => Substring.trimr ~1));
val () = p "Time.fmt" (fn () => raisesSize (fn () => Time.fmt ~1 Time.zeroTime));
val () = p "tabulate" (fn () =>
  raisesSize (fn () => Vector.tabulate (Vector.maxLen + 1, fn i => i)) andalso
  raisesSize (fn () => CharVector.tabulate (CharVector.maxLen + 1, fn _ => #"a")) andalso
  raisesSize (fn () => Array2.array (valOf Int.maxInt, 2, 0)) andalso
  raisesSize (fn () => Array2.tabulate Array2.RowMajor (valOf Int.maxInt, 2, fn _ => 0)));

fun date (offset, d) = Date.date {year = 2000, month = Date.Jan, day = d, hour = 12, minute = 0,
                                  second = 0, offset = Option.map Time.fromSeconds offset};
val () = p "an offset of more than a day" (fn () =>
  let val d = date (SOME 90000, 10)
  in Date.day d = 11 andalso Option.map Time.toSeconds (Date.offset d) = SOME 3600 end);
val () = p "Date.fmt" (fn () => Date.fmt "%F %T%D%x" (date (SOME 0, 1)) = "F TD01/01/00");
val () = p "Date.scan takes what toString writes" (fn () =>
  map (isSome o Date.fromString)
      ["Sat Jan 01 12:30:45 2000", "  Sat Jan 01 12:30:45 2000", "Sat Jan 1 12:30:45 2000",
       "Sat Jan  1 12:30:45 2000", "Sat Jan 01 12:30:45 20"]
  = [true, true, false, false, false]);

(* A bare double quote ends C text; a bare single quote does not. *)
val () = p "fromCString" (fn () =>
  Char.fromCString "\"" = NONE andalso Char.fromCString "'" = SOME #"'" andalso
  String.fromCString "a\"b" = SOME "a" andalso String.fromCString "it's" = SOME "it's");
val () = p "a real timer" (fn () =>
  let val r = Timer.startRealTimer ()
      fun fib n = if n < 2 then 1 else fib (n - 1) + fib (n - 2)
      val a = Timer.checkRealTimer r
  in Time.< (Time.zeroTime, a) andalso fib 15 > 0 andalso Time.< (a, Timer.checkRealTimer r) end);
val () = print "done\n";
