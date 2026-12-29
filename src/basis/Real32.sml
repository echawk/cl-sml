(*
 * cl-sml: Standard ML Basis Library, structure Real32: IEEE single precision
 * (not part of HaMLet's basis).
 *
 * A Real32.real is the double with the same value.  Its operations round the
 * double result to the nearest single; for +, -, *, / and sqrt that gives
 * what rounding the exact result once would (a double has more than twice a
 * single's bits), and Real's operations that never need rounding are used as
 * they are.
 *)

structure Real32 :> REAL =
struct
  type real      = Real.real
  structure IEEE = IEEEReal

  local
    (* the nearest single, in the current rounding mode *)
    val single = use{b = "Real32.round"} : real -> real
  in
    structure Math =
    struct
      type real   = real

      val e       = single Math.e
      val pi      = single Math.pi
      val sqrt    = single o Math.sqrt
      val sin     = single o Math.sin
      val cos     = single o Math.cos
      val tan     = single o Math.tan
      val asin    = single o Math.asin
      val acos    = single o Math.acos
      val atan    = single o Math.atan
      val atan2   = single o Math.atan2
      val exp     = single o Math.exp
      val pow     = single o Math.pow
      val ln      = single o Math.ln
      val log10   = single o Math.log10
      val sinh    = single o Math.sinh
      val cosh    = single o Math.cosh
      val tanh    = single o Math.tanh
    end

    val radix        = 2
    val precision    = 24

    val maxFinite    = 3.40282346638528859811704183484516925440E38
    val minPos       = 1.40129846432481707092372958328991613128E~45
    val minNormalPos = 1.17549435082228750796873653722224567782E~38
    val posInf       = Real.posInf
    val negInf       = Real.negInf

    fun toLarge x    = x
    (* rounded once, from the exact value *)
    val fromLarge'   = use{b = "Real32.fromLarge"} : int * LargeReal.real -> real
    fun fromLarge IEEE.TO_NEAREST x = fromLarge'(0, x)
      | fromLarge IEEE.TO_NEGINF  x = fromLarge'(1, x)
      | fromLarge IEEE.TO_POSINF  x = fromLarge'(2, x)
      | fromLarge IEEE.TO_ZERO    x = fromLarge'(3, x)

    val fromInt      = use{b = "Real32.fromInt"} : Int.int -> real
    val fromLargeInt = use{b = "Real32.fromInt"} : LargeInt.int -> real
    val floor        = Real.floor
    val ceil         = Real.ceil
    val trunc        = Real.trunc
    val round        = Real.round
    val realFloor    = Real.realFloor
    val realCeil     = Real.realCeil
    val realTrunc    = Real.realTrunc
    val realRound    = Real.realRound
    val toInt        = Real.toInt
    val toLargeInt   = Real.toLargeInt

    val abs          = Real.abs
    val op~          = Real.~
    val op+          = single o Real.+
    val op-          = single o Real.-
    val op*          = single o Real.*
    val op/          = single o Real./
    val rem          = Real.rem
    val *+           = single o Real.*+
    val *-           = single o Real.*-

    val op>          = Real.>
    val op>=         = Real.>=
    val op<          = Real.<
    val op<=         = Real.<=
    val op==         = Real.==
    val op?=         = Real.?=
    val op!=         = Real.!=
    val compareReal  = Real.compareReal
    val compare      = Real.compare

    val isFinite     = Real.isFinite
    val isNan        = Real.isNan
    fun isNormal x   = isFinite x andalso Real.>=(abs x, minNormalPos)
    val signBit      = Real.signBit
    val checkFloat   = Real.checkFloat
    val copySign     = Real.copySign
    val nextAfter    = use{b = "Real32.nextAfter"} : real * real -> real

    val min          = Real.min
    val max          = Real.max
    val sign         = Real.sign
    val sameSign     = Real.sameSign
    val unordered    = Real.unordered

    fun class x      = case Real.class x of
                         IEEE.NORMAL => if isNormal x then IEEE.NORMAL else IEEE.SUBNORMAL
                       | c           => c

    val toManExp     = Real.toManExp
    fun fromManExp r = single(Real.fromManExp r)
    val split        = Real.split
    val realMod      = Real.realMod

    val toDigits     = use{b = "Real32.toDigits"} : real -> int list * int
    val fromDigits   = use{b = "Real32.fromDigits"} : int list * int * bool -> real

    fun toDecimal x  =
        let
          val class = class x
          val (digits, exp) = case class of
                                IEEE.NORMAL    => toDigits(abs x)
                              | IEEE.SUBNORMAL => toDigits(abs x)
                              | _              => (nil, 0)
        in
          {class = class, sign = if isNan x then false else signBit x, digits = digits, exp = exp}
        end

    fun fromDecimal (d as {class, sign, digits, exp}) =
        case class of
          IEEE.NORMAL    => finite d
        | IEEE.SUBNORMAL => finite d
        | _              => Real.fromDecimal d
    and finite {class, sign, digits, exp} =
        if List.all (fn d => Int.<=(0, d) andalso Int.<=(d, 9)) digits
        then SOME(copySign(fromDigits(digits, exp, sign), if sign then ~1.0 else 1.0))
        else NONE

    (* the others write as many digits of the exact value as they are told *)
    fun fmt StringCvt.EXACT x = IEEE.toString(toDecimal x)
      | fmt f x               = Real.fmt f x

    fun scan getc src =
        case IEEE.scan getc src of
          SOME(d, src') => Option.map (fn x => (x, src')) (fromDecimal d)
        | NONE          => NONE

    val toString     = Real.toString
    val fromString   = StringCvt.scanString scan
  end
end;
