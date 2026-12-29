(*
 * (c) Andreas Rossberg 2001-2025
 *
 * Standard ML Basis Library
 *
 * Note: Incomplete.
 *)

structure String :> STRING
  where type string = string
  where type char = Char.char =
struct
  type string                 = string
  type char                   = Char.char

  val maxSize                 = use{b = "String.maxSize"} () : int
  val size                    = use{b = "String.size"} : string -> int
  val sub                     = use{b = "String.sub"} : string * int-> char
  val str                     = use{b = "String.str"} : char -> string
  val op^                     = use{b = "String.^"} : string * string -> string

  (* cl-sml: concat, implode and substring are primitives; HaMLet's build
   * their results one string at a time, in quadratic time. *)
  fun concat l                = (use{b = "String.concat"} : string list -> string) l

  fun concatWith s nil        = ""
    | concatWith s (s'::l)    =
        concat(s' :: List.foldr (fn (s'', l') => s :: s'' :: l') nil l)

  fun implode l               = (use{b = "String.implode"} : char list -> string) l
  fun explode s               = explode'(s, size s - 1, nil)
  and explode'(s, i, l)       = if i < 0 then l else
                                explode'(s, i - 1, sub(s, i)::l)

  fun substring x             =
      (use{b = "String.substring"} : string * int * int -> string) x

  fun extract(s, i, NONE)     = if i < 0 orelse i > size s
                                then raise Subscript
                                else substring(s, i, size s - i)
    | extract(s, i, SOME j)   = substring(s, i, j)

  fun map f s                 = implode(List.map f (explode s))
  fun translate f s           = concat(List.map f (explode s))

  fun fields f s = fields'(f, s, 0, 0)
  and fields'(f, s, i, j) =
      if j = size s then
        substring(s, i, j - i)::nil
      else if f(sub(s, j)) then
        substring(s, i, j - i)::fields'(f, s, j + 1, j + 1)
      else
        fields'(f, s, i, j + 1)

  fun tokens f s = List.filter (fn s => Bool.not(s = "")) (fields f s)

  fun isPrefix s1 s2 = isPrefix'(s1, s2, 0)
  and isPrefix'(s1, s2, i) =
      i = size s1 orelse
        i < size s2 andalso
        sub(s1, i) = sub(s2, i) andalso
        isPrefix'(s1, s2, i + 1)

  fun isSuffix s1 s2 = isSuffix'(s1, s2, 0)
  and isSuffix'(s1, s2, i) =
      i = size s1 orelse
        i < size s2 andalso
        sub(s1, size s1 - i - 1) = sub(s2, size s2 - i - 1) andalso
        isSuffix'(s1, s2, i + 1)

  fun isSubstring s1 s2 = isSubstring'(s1, s2, 0)
  and isSubstring'(s1, s2, i) =
      i + size s1 <= size s2 andalso
        (isSubstring''(s1, s2, i, 0) orelse
         isSubstring'(s1, s2, i + 1))
  and isSubstring''(s1, s2, i, j) =
      j = size s1 orelse
        sub(s1, j) = sub(s2, i + j) andalso
        isSubstring''(s1, s2, i, j + 1)

  fun collate f (s, t) = collate'(f, s, t, 0)
  and collate'(f, s, t, i) =
      case (i = size s, i = size t) of
        (true,  true ) => EQUAL
      | (true,  false) => LESS
      | (false, true ) => GREATER
      | (false, false) =>
        case f(sub(s, i), sub(t, i)) of
          EQUAL => collate'(f, s, t, i + 1)
        | other => other

  (* cl-sml: the comparison of strings is a primitive *)
  fun compare(s : string, t)  = if s = t then EQUAL
                                else if s < t then LESS else GREATER

  val op<  = use{b = "String.<"}  : string * string -> bool
  val op<= = use{b = "String.<="} : string * string -> bool
  val op>  = use{b = "String.>"}  : string * string -> bool
  val op>= = use{b = "String.>="} : string * string -> bool

  val toString  = translate Char.toString
  val toCString = translate Char.toCString

  infix >>=
  fun NONE     >>= f = NONE
    | (SOME x) >>= f = f x

  fun scan getc src =
      scan' [] getc src >>= (fn(cs, src') =>
        case (scanOptGap' getc src', cs) of
          (SOME src'', _) => SOME(implode(List.rev cs), src'')
        | (NONE, nil)     =>
          (* cl-sml: nothing converted, though there is something *)
          (case getc src' of
             NONE   => SOME("", src')
           | SOME _ => NONE)
        | (NONE, _)       => SOME(implode(List.rev cs), src')
      )
  and scan' cs getc src =
      case Char.scan getc src of
        SOME(c, src') => scan' (c::cs) getc src'
      | NONE => SOME(cs, src)

  and scanGap getc src =
      getc src >>= (fn(c, src') =>
        if c = #"\\" then SOME src' else
        if Char.isSpace c then scanGap getc src' else
        NONE
      )

  and scanOptGap getc src = SOME(Option.getOpt(scanOptGap' getc src, src))
  and scanOptGap' getc src =
      getc src >>= (fn(c1, src') =>
      getc src' >>= (fn(c2, src'') =>
        if c1 = #"\\" andalso Char.isSpace c2
        then scanGap getc src'' >>= scanOptGap getc
        else NONE
      ))

  fun scanString f s = Option.map #1 (f (reader s) 0 : ('a * int) option)
  and reader s i     = SOME(sub(s, i), i + 1) handle Subscript => NONE

  val fromString = scanString scan

  (* cl-sml: Char.fromCString converts one character, without saying how
   * much of the string it took. *)
  fun fromCString s =
      let
        val n = size s
        fun run(p, i, most) =
            if most = 0 orelse i = n then i else
            if p(sub(s, i)) then run(p, i + 1, most - 1) else i
        fun isOctDigit c = Char.contains "01234567" c
        (* where the character at i, which Char.fromCString took, ends *)
        fun next i =
            case sub(s, i) of
              #"\\" => escape(i, sub(s, i + 1))
            | _     => i + 1
        and escape(i, c) =
            case c of
              #"x" => run(Char.isHexDigit, i + 2, n)
            | #"^" => i + 3
            | _    => if isOctDigit c then run(isOctDigit, i + 1, 3) else i + 2
        fun loop(i, cs) =
            if i = n then SOME(implode(List.rev cs)) else
            case Char.fromCString(extract(s, i, NONE)) of
              SOME c => loop(next i, c::cs)
            | NONE   => if i = 0 then NONE else SOME(implode(List.rev cs))
      in
        loop(0, [])
      end
end;
