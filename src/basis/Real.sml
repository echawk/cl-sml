(*
 * (c) Andreas Rossberg 2001-2025
 *
 * Standard ML Basis Library
 *
 * Notes:
 * - Incomplete
 * - toString is currently implemented as primitive (it shouldn't be).
 * - cl-sml: the functions HaMLet leaves out because some implementations
 *   lack them are cl-sml primitives, as are fmt, toManExp and fromManExp.
 *)

structure Real :> REAL where type real = real =
struct
  type real                   = real
  structure Math              = Math
  structure IEEE              = IEEEReal

  val radix                   = use{b = "Real.radix"} () : int
  val precision               = use{b = "Real.precision"} () : int

  val maxFinite               = use{b = "Real.maxFinite"} () : real
  val minPos                  = use{b = "Real.minPos"} () : real
  val minNormalPos            = use{b = "Real.minNormalPos"} () : real
  val posInf                  = 1.0/0.0
  val negInf                  = ~1.0/0.0

  fun toLarge x               = x
  fun fromLarge _ x           = x

  val fromInt                 = use{b = "Real.fromInt"} : Int.int -> real
  val floor                   = use{b = "Real.floor"}   : real -> Int.int
  val ceil                    = use{b = "Real.ceil"}    : real -> Int.int
  val trunc                   = use{b = "Real.trunc"}   : real -> Int.int
  val round                   = use{b = "Real.round"}   : real -> Int.int
  val realFloor               = use{b = "Real.realFloor"} : real -> real
  val realCeil                = use{b = "Real.realCeil"}  : real -> real
  val realTrunc               = use{b = "Real.realTrunc"} : real -> real
  val realRound               = use{b = "Real.realRound"} : real -> real

  fun toInt IEEE.TO_NEGINF    = floor
    | toInt IEEE.TO_POSINF    = ceil
    | toInt IEEE.TO_ZERO      = trunc
    | toInt IEEE.TO_NEAREST   = round

  val toLargeInt              = use{b = "Real.toLargeInt"} : IEEEReal.rounding_mode -> real -> LargeInt.int
  val fromLargeInt            = use{b = "Real.fromInt"} : LargeInt.int -> real
(*
  val toDecimal : real -> IEEEReal.decimal_approx
  val fromDecimal : IEEEReal.decimal_approx -> real
*)

  val abs                     = abs : real -> real
  val op~                     = op~ : real -> real
  val op+                     = op+ : real * real -> real
  val op-                     = op- : real * real -> real
  val op*                     = op* : real * real -> real
  val op/                     = op/ : real * real -> real
  val rem                     = use{b = "Real.rem"} : real * real -> real
  fun *+(x, y, z)             = x*y + z
  fun *-(x, y, z)             = x*y - z

  val op>                     = op>  : real * real -> bool
  val op>=                    = op>= : real * real -> bool
  val op<                     = op<  : real * real -> bool
  val op<=                    = op<= : real * real -> bool
  val op==                    = use{b = "Real.=="} : real * real -> bool
  val op?=                    = use{b = "Real.?="} : real * real -> bool
  val op!=                    = Bool.not o op==
  fun compareReal(i, j)       = if i < j then IEEE.LESS
                                else if ==(i, j) then IEEE.EQUAL
                                else if i > j then IEEE.GREATER
                                else IEEE.UNORDERED
  fun compare(i, j)           = case compareReal(i, j) of
                                  IEEE.LESS      => LESS
                                | IEEE.EQUAL     => EQUAL
                                | IEEE.GREATER   => GREATER
                                | IEEE.UNORDERED => raise IEEE.Unordered

  val isFinite                = use{b = "Real.isFinite"}   : real -> bool
  val isNan                   = use{b = "Real.isNan"}      : real -> bool
  val isNormal                = use{b = "Real.isNormal"}   : real -> bool
  val signBit                 = use{b = "Real.signBit"}    : real -> bool
  val checkFloat              = use{b = "Real.checkFloat"} : real -> real
  val copySign                = use{b = "Real.copySign"}   : real * real -> real
  val nextAfter               = use{b = "Real.nextAfter"}  : real * real -> real

  (* a NaN is not less or greater than anything: the other operand *)
  fun min(x, y)               = if x < y orelse isNan y then x else y
  fun max(x, y)               = if x > y orelse isNan y then x else y
  fun sign x                  = if isNan x then raise Domain else
                                if ==(x, 0.0) then 0 else
                                if x > 0.0 then 1 else ~1
  fun sameSign(x, y)          = signBit x = signBit y
  fun unordered(x, y)         = isNan x orelse isNan y

  fun class x                 = if isNan x then IEEE.NAN
                                else if Bool.not(isFinite x) then IEEE.INF
                                else if ==(x, 0.0) then IEEE.ZERO
                                else if isNormal x then IEEE.NORMAL
                                else IEEE.SUBNORMAL

  val toManExp                = use{b = "Real.toManExp"}
                                  : real -> {man : real, exp : int}
  val fromManExp              = use{b = "Real.fromManExp"}
                                  : {man : real, exp : int} -> real
  fun split x                 = if isFinite x
                                then let val whole = realTrunc x
                                     in {whole = whole, frac = x - whole} end
                                else if isNan x then {whole = x, frac = x}
                                else {whole = x, frac = copySign(0.0, x)}
  fun realMod x               = #frac(split x)

  (* (kind, digits) -> real -> string; kind 0 is SCI, 1 FIX, 2 GEN, 3 EXACT *)
  val fmt'                    = use{b = "Real.fmt"} : int * int -> real -> string
  fun fmt (StringCvt.SCI NONE)     = fmt'(0, 6)
    | fmt (StringCvt.SCI (SOME n)) = if Int.<(n, 0) then raise Size else fmt'(0, n)
    | fmt (StringCvt.FIX NONE)     = fmt'(1, 6)
    | fmt (StringCvt.FIX (SOME n)) = if Int.<(n, 0) then raise Size else fmt'(1, n)
    | fmt (StringCvt.GEN NONE)     = fmt'(2, 12)
    | fmt (StringCvt.GEN (SOME n)) = if Int.<(n, 1) then raise Size else fmt'(2, n)
    | fmt StringCvt.EXACT          = fmt'(3, 0)

  fun value c = fromInt(Int.-(Char.ord c, Char.ord #"0"))

  infix >>=
  fun NONE     >>= f = NONE
    | (SOME x) >>= f = f x

  fun scanSign getc src =
      case getc src of
        SOME(#"-", src') => SOME(~1.0, src')
      | SOME(#"~", src') => SOME(~1.0, src')
      | SOME(#"+", src') => SOME(1.0, src')
      | _                => SOME(1.0, src)

  fun scanTextual ss getc src =
      if Substring.size ss = 0 then SOME src else
      getc src >>= (fn(c, src') =>
        if Char.toLower c = Substring.sub(ss, 0)
        then scanTextual (Substring.triml 1 ss) getc src'
        else NONE
      )

  (* cl-sml: the mantissa and exponent are collected as digits and
   * converted exactly, rather than accumulated in reals (which rounds at
   * each step, so that "0.3" did not read as 0.3). *)
  val fromDecimal' = use{b = "Real.fromDecimalString"} : string -> real

  fun scanDigits getc src =
      let
        fun loop(cs, src) =
            case getc src of
              SOME(c, src') =>
                if Char.isDigit c then loop(c::cs, src') else (cs, src)
            | NONE => (cs, src)
        val (cs, src') = loop(nil, src)
      in
        (String.implode(List.rev cs), src')
      end

  (* "W.F" for at least one digit in W or F *)
  fun scanMantissa getc src =
      let
        val (whole, src1) = scanDigits getc src
        val (frac, src2) =
            case getc src1 of
              SOME(#".", src') =>
                (case scanDigits getc src' of
                   ("", _) => ("", src1)
                 | result => result)
            | _ => ("", src1)
      in
        if whole = "" andalso frac = "" then NONE
        else SOME(String.concat[whole, ".", frac], src2)
      end

  (* the exponent's digits, with "-" when negative *)
  fun scanExp getc src =
      getc src >>= (fn(c, src1) =>
        if c = #"e" orelse c = #"E" then
          let
            val (sign, src2) =
                case getc src1 of
                  SOME(#"-", src') => ("-", src')
                | SOME(#"~", src') => ("-", src')
                | SOME(#"+", src') => ("", src')
                | _ => ("", src1)
          in
            case scanDigits getc src2 of
              ("", _) => NONE
            | (digits, src3) => SOME(String.concat[sign, digits], src3)
          end
        else NONE
      )

  fun scan getc src =
      scanSign getc (StringCvt.skipWS getc src) >>= (fn(sign, src1) =>
        case scanTextual (Substring.full "infinity") getc src1 of
          SOME src2 => SOME(sign*posInf, src2)
        | NONE =>
        case scanTextual (Substring.full "inf") getc src1 of
          SOME src2 => SOME(sign*posInf, src2)
        | NONE =>
        case scanTextual (Substring.full "nan") getc src1 of
          SOME src2 => SOME(0.0*posInf, src2)
        | NONE =>
        scanMantissa getc src1 >>= (fn(man, src2) =>
          let
            val signText = if sign < 0.0 then "-" else ""
            val (exp, src3) = case scanExp getc src2 of
                                NONE => ("0", src2)
                              | SOME result => result
          in
            SOME(fromDecimal'(String.concat[signText, man, "E", exp]), src3)
          end
        )
      )

  val toString   = use{b = "Real.toString"} : real -> string
  val fromString = StringCvt.scanString scan
end;
