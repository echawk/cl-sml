(*
 * (c) Andreas Rossberg 2001-2025
 *
 * Standard ML Basis Library
 *)

structure IEEEReal :> IEEE_REAL =
struct
  exception Unordered

  datatype real_order    = LESS | EQUAL | GREATER | UNORDERED
  datatype rounding_mode = TO_NEAREST | TO_NEGINF | TO_POSINF | TO_ZERO
  datatype float_class   = NAN | INF | ZERO | NORMAL | SUBNORMAL

  (* cl-sml: the modes by number, in the order above. *)
  val setMode = use{b = "IEEEReal.setRoundingMode"} : int -> unit
  val getMode = use{b = "IEEEReal.getRoundingMode"} : unit -> int
  fun setRoundingMode mode =
      setMode(case mode of TO_NEAREST => 0 | TO_NEGINF => 1 | TO_POSINF => 2 | TO_ZERO => 3)
  fun getRoundingMode() =
      case getMode() of 0 => TO_NEAREST | 1 => TO_NEGINF | 2 => TO_POSINF | _ => TO_ZERO

  (* 0.d1d2...dn * 10^exp for digits = [d1, d2, ..., dn] *)
  type decimal_approx = {class : float_class, sign : bool, digits : int list, exp : int}

  fun toString {class, sign, digits, exp} =
      let
        fun number() =
            String.concat["0.", String.concat(List.map Int.toString digits),
                          if exp = 0 then "" else String.concat["E", Int.toString exp]]
      in
        String.concat[if sign then "~" else "",
                      case class of NAN => "nan" | INF => "inf" | ZERO => "0.0" | _ => number()]
      end

  fun scanSign getc src =
      case getc src of
        SOME(#"-", src') => (true, src')
      | SOME(#"~", src') => (true, src')
      | SOME(#"+", src') => (false, src')
      | _                => (false, src)

  fun scanText nil getc src = SOME src
    | scanText (c::cs) getc src =
      case getc src of
        SOME(c', src') => if Char.toLower c' = c then scanText cs getc src' else NONE
      | NONE => NONE

  (* the digits read, the last one first *)
  fun scanDigits getc (ds, src) =
      case getc src of
        SOME(c, src') =>
          if Char.isDigit c then scanDigits getc ((Char.ord c - 48)::ds, src') else (ds, src)
      | NONE => (ds, src)

  fun dropZeros(0::ds) = dropZeros ds
    | dropZeros ds     = ds

  (* `E' and an exponent, NONE if it is beyond int *)
  fun scanExp getc src =
      case getc src of
        SOME(c, src1) =>
          if Char.toLower c = #"e" then
          let val (negative, src2) = scanSign getc src1 in
            case scanDigits getc (nil, src2) of
              (nil, _)   => NONE
            | (ds, src3) =>
                SOME(negative,
                     SOME(List.foldr (fn(d, n) => 10*n + d) 0 ds) handle Overflow => NONE,
                     src3)
          end
          else NONE
      | NONE => NONE

  (* W, W.F or .F and maybe an exponent *)
  fun scanNumber sign getc src =
      let
        val (whole, src1) = scanDigits getc (nil, src)
        val (all, src2) =
            case getc src1 of
              SOME(#".", src') =>
                (case scanDigits getc (whole, src') of
                   (ds, src'') => if List.length ds = List.length whole
                                  then (whole, src1) else (ds, src''))
            | _ => (whole, src1)
        val (negative, exp, src3) =
            case scanExp getc src2 of NONE => (false, SOME 0, src2) | SOME result => result
        val zero = {class = ZERO, sign = sign, digits = nil, exp = 0}
        (* the digits without the zeros at the end, the last one first *)
        fun approx nil = zero
          | approx ds  =
            let
              val digits = dropZeros(List.rev ds)
              val point  = List.length whole - (List.length ds - List.length digits)
              val n      = case exp of SOME n => n | NONE => raise Overflow
            in
              {class = NORMAL, sign = sign, digits = digits,
               exp = if negative then point - n else point + n}
            end
            (* The exponent is beyond int. *)
            handle Overflow => if negative then zero
                               else {class = INF, sign = sign, digits = nil, exp = 0}
      in
        if List.null all then NONE else SOME(approx(dropZeros all), src3)
      end

  fun scan getc src =
      let
        val (sign, src1) = scanSign getc (StringCvt.skipWS getc src)
        fun special class = {class = class, sign = sign, digits = nil, exp = 0}
        fun text cs = scanText (String.explode cs) getc src1
      in
        case scanNumber sign getc src1 of
          SOME result => SOME result
        | NONE =>
        case text "infinity" of
          SOME src2 => SOME(special INF, src2)
        | NONE =>
        case text "inf" of
          SOME src2 => SOME(special INF, src2)
        | NONE =>
        case text "nan" of
          SOME src2 => SOME(special NAN, src2)
        | NONE => NONE
      end

  fun fromString s = StringCvt.scanString scan s
end;
