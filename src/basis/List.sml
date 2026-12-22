(*
 * (c) Andreas Rossberg 2001-2025
 *
 * Standard ML Basis Library
 *)

structure List :> LIST =
struct
  datatype list               = datatype list

  exception Empty             = Empty

  fun null nil                = true
    | null _                  = false

  fun length nil              = 0
    | length(x::l')           = 1 + length l'

  fun hd(x::l')               = x
    | hd  _                   = raise Empty

  fun tl(x::l')               = l'
    | tl  _                   = raise Empty

  fun last(x::nil)            = x
    | last(x::l')             = last l'
    | last  nil               = raise Empty

  fun getItem(x::l')          = SOME(x, l')
    | getItem nil             = NONE

  fun nth(x::l', 0)           = x
    | nth(x::l', i)           = nth(l', i - 1)
    | nth(nil,   i)           = raise Subscript

  fun rev l                   = rev'(l, nil)
  and rev'(nil, xs)           = xs
    | rev'(x::l', xs)         = rev'(l', x::xs)

  fun revAppend( nil,   l2)   = l2
    | revAppend(x::l1', l2)   = revAppend(l1', x::l2)

  (* cl-sml: the functions that build a list do it in reverse and then
   * reverse it.  HaMLet's recur to the end of the list first, which takes
   * stack in proportion and more time. *)
  fun l1 @ l2                 = revAppend(rev l1, l2)

  fun concat l                = concat'(rev l, nil)
  and concat'(nil, xs)        = xs
    | concat'(xs::l', xs')    = concat'(l', xs @ xs')

  fun take(l, i)              = take'(l, i, nil)
  and take'(l,     0, xs)     = rev xs
    | take'(x::l', i, xs)     = take'(l', i - 1, x::xs)
    | take'(nil,   i, xs)     = raise Subscript

  fun drop(l,     0)          = l
    | drop(x::l', i)          = drop(l', i - 1)
    | drop(nil,   i)          = raise Subscript

  fun app f nil               = ()
    | app f (x::l')           = (f x ; app f l')

  fun map f l                 = map'(f, l, nil)
  and map'(f, nil,   ys)      = rev ys
    | map'(f, x::l', ys)      = map'(f, l', f x :: ys)

  fun mapPartial f l          = mapPartial'(f, l, nil)
  and mapPartial'(f, nil,   ys) = rev ys
    | mapPartial'(f, x::l', ys) = case f x of
                                    NONE   => mapPartial'(f, l', ys)
                                  | SOME y => mapPartial'(f, l', y::ys)

  fun find f nil              = NONE
    | find f (x::l')          = if f x then SOME x else find f l'

  fun filter f l              = filter'(f, l, nil)
  and filter'(f, nil,   xs)   = rev xs
    | filter'(f, x::l', xs)   = filter'(f, l', if f x then x::xs else xs)

  fun partition f l           = partition'(f, l, nil, nil)
  and partition'(f, nil,   l1, l2) = (rev l1, rev l2)
    | partition'(f, x::l', l1, l2) = if f x then partition'(f, l', x::l1, l2)
                                     else partition'(f, l', l1, x::l2)

  fun foldl f b nil           = b
    | foldl f b (x::l')       = foldl f (f(x, b)) l'

  fun foldr f b l             = foldl f b (rev l)

  fun exists f nil            = false
    | exists f (x::l')        = f x orelse exists f l'
  fun all f l                 = Bool.not(exists (Bool.not o f) l)

  fun tabulate(n, f)          = if n < 0 then raise Size
                                else tabulate'(n, f, 0, nil)
  and tabulate'(n, f, i, l)   = if i = n then rev l
                                else tabulate'(n, f, i + 1, (f i)::l)

  fun collate f (nil, nil)    = EQUAL
    | collate f (nil, l2)     = LESS
    | collate f (l1,  nil)    = GREATER
    | collate f (x1::l1', x2::l2') =
        case f(x1, x2) of
          EQUAL => collate f (l1', l2')
        | other => other
end;
