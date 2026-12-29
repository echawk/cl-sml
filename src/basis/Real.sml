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

  (* cl-sml: conversion is exact, by integer arithmetic: to the shortest
   * digits that read back as the number, and from any digits to the
   * nearest number. *)
  val toDigits                = use{b = "Real.toDigits"} : real -> int list * int
  val fromDigits              = use{b = "Real.fromDigits"} : int list * int * bool -> real

  fun toDecimal x             =
      let
        val class = class x
        val (digits, exp) = case class of
                              IEEE.NORMAL    => toDigits(abs x)
                            | IEEE.SUBNORMAL => toDigits(abs x)
                            | _              => (nil, 0)
      in
        (* The sign of a NaN differs between processors, so it is left out. *)
        {class = class, sign = if isNan x then false else signBit x, digits = digits, exp = exp}
      end

  fun fromDecimal {class, sign, digits, exp} =
      let
        fun signed x = SOME(copySign(x, if sign then ~1.0 else 1.0))
      in
        case class of
          IEEE.ZERO => signed 0.0
        | IEEE.INF  => signed posInf
        | IEEE.NAN  => signed(posInf - posInf)
        | _         => if List.all (fn d => Int.<=(0, d) andalso Int.<=(d, 9)) digits
                       then signed(fromDigits(digits, exp, sign)) else NONE
      end

  fun scan getc src           =
      case IEEE.scan getc src of
        SOME(d, src') => Option.map (fn x => (x, src')) (fromDecimal d)
      | NONE          => NONE

  val toString   = use{b = "Real.toString"} : real -> string
  val fromString = StringCvt.scanString scan
end;
