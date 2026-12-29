(*
 * (c) Andreas Rossberg 2001-2025
 *
 * Standard ML Basis Library
 *)

structure Word :> WORD where type word = word =
struct
  type word        = word

  val wordSize     = use{b = "Word.wordSize"} () : int

  (* cl-sml: LargeWord is Word64 *)
  val toLarge      = use{b = "Word.toLarge"} : word -> LargeWord.word
  val toLargeX     = use{b = "Word.toLargeX"} : word -> LargeWord.word
  val fromLarge    = use{b = "Word.fromLarge"} : LargeWord.word -> word
  val toLargeWord  = toLarge
  val toLargeWordX = toLargeX
  val fromLargeWord = fromLarge
  val toInt        = use{b = "Word.toInt"} : word -> Int.int
  val toIntX       = use{b = "Word.toIntX"} : word -> Int.int
  val fromInt      = use{b = "Word.fromInt"} : Int.int -> word
  val toLargeInt   = use{b = "Word.toLargeInt"} : word -> LargeInt.int
  val toLargeIntX  = use{b = "Word.toLargeIntX"} : word -> LargeInt.int
  val fromLargeInt = use{b = "Word.fromLargeInt"} : LargeInt.int -> word

  open StringCvt

  fun base BIN = 0w2
    | base OCT = 0w8
    | base DEC = 0w10
    | base HEX = 0w16

  fun isDigit BIN = (fn c => #"0" <= c andalso c <= #"1")
    | isDigit OCT = (fn c => #"0" <= c andalso c <= #"7")
    | isDigit DEC = Char.isDigit
    | isDigit HEX = Char.isHexDigit

  fun digit i =
      Char.chr(if i < 10 then Char.ord #"0" + i else Char.ord #"A" + i - 10)

  fun value c =
      Char.ord(Char.toUpper c) -
        (if c < #"A" then Char.ord #"0" else Char.ord #"A" - 10)

  (* cl-sml: reduced first, as unchecked code may pass any integer *)
  fun fmt radix w      = fmt0(radix, fromInt(toInt w))
  and fmt0(radix, 0w0) = "0"
    | fmt0(radix, i)   = fmt'(base radix, i, [])
  and fmt'(b, 0w0, cs) = String.implode cs
    | fmt'(b, i, cs)   = fmt'(b, i div b, digit(toInt(i mod b)) :: cs)


  infix >>=
  fun NONE     >>= f = NONE
    | (SOME x) >>= f = f x

  fun scanPrefix radix getc src =
      getc src  >>= (fn(c1, src1) =>
      getc src1 >>= (fn(c2, src2) =>
        if Bool.not(c1 = #"0") then NONE else
        if radix = HEX andalso (c2 = #"x" orelse c2 = #"X") then SOME src2 else
        if Bool.not(c2 = #"w") then NONE else
        (* cl-sml: 0wx only in hexadecimal, and there 0w is no prefix *)
        if Bool.not(radix = HEX) then SOME src2 else
        getc src2 >>= (fn(c3, src3) =>
          if c3 = #"x" orelse c3 = #"X" then SOME src3 else NONE
        )
      ))
  fun scanOptPrefix radix getc src =
      case scanPrefix radix getc src of
        SOME src' => SOME src'
      | NONE      => SOME src

  fun scanNum (isDigit, base) getc src =
      scanNum' (isDigit, base, 0w0, 0) getc src >>= (fn(w, k, src') =>
        if k > 0 then SOME(w, src') else NONE
      )
  and scanNum' (isDigit, base, w, k) getc src =
      case getc src of
        SOME(c, src') =>
          if Bool.not(isDigit c) then SOME(w, k, src) else
          if w > ~(0w1) div base then raise Overflow else
          scanNum' (isDigit, base, base*w + fromInt(value c), k + 1) getc src'
      | NONE => SOME(w, k, src)

  (* cl-sml: when a prefix has no digits after it, "0" alone is the number
   * (the fallback scanned with base 0w0, and "0wx" raised Div) *)
  fun scan radix getc src =
      let val src0 = skipWS getc src in
      scanOptPrefix radix getc src0 >>= (fn src1 =>
        case scanNum (isDigit radix, base radix) getc src1 of
          SOME(num, src2) => SOME(num, src2)
        | NONE => scanNum (isDigit radix, base radix) getc src0
      )
      end

  val toString   = fmt StringCvt.HEX
  val fromString = StringCvt.scanString(scan StringCvt.HEX)


  val notb   = use{b = "Word.notb"} : word -> word
  val orb    = use{b = "Word.orb"}  : word * word -> word
  val xorb   = use{b = "Word.xorb"} : word * word -> word
  val andb   = use{b = "Word.andb"} : word * word -> word
  val <<     = use{b = "Word.<<"}   : word * word -> word
  val >>     = use{b = "Word.>>"}   : word * word -> word
  val ~>>    = use{b = "Word.~>>"}  : word * word -> word
  (* cl-sml: primitives, which reduce modulo 2^wordSize whether or not the
   * program was checked (overloaded operators are only resolved then). *)
  val op+    = use{b = "Word.+"} : word * word -> word
  val op-    = use{b = "Word.-"} : word * word -> word
  val op*    = use{b = "Word.*"} : word * word -> word
  val op div = use{b = "Word.div"} : word * word -> word
  val op mod = use{b = "Word.mod"} : word * word -> word
  fun ~w     = notb(w - 0w1)

  val op>    = op>  : word * word -> bool
  val op>=   = op>= : word * word -> bool
  val op<    = op<  : word * word -> bool
  val op<=   = op<= : word * word -> bool

  fun compare(i, j) =
      if i < j then LESS else if i = j then EQUAL else GREATER

  fun min(i, j) = if i < j then i else j
  fun max(i, j) = if i > j then i else j
end;
