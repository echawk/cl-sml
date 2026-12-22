(* Equality of datatypes, lists, options and tuples. *)
datatype exp = Var of string | Num of int | Add of exp * exp | Mul of exp * exp | Neg of exp | Hole;
fun build 0 = Num 7
  | build n = case n mod 4 of
                0 => Add (build (n - 1), Var "x")
              | 1 => Mul (Num n, build (n - 1))
              | 2 => Neg (build (n - 1))
              | _ => Add (build (n - 1), build (n div 4));
val e1 = build 60;
val e2 = build 60;
fun exps 0 acc = acc | exps n acc = exps (n - 1) (if e1 = e2 then acc + 1 else acc);
datatype 'a tree = Leaf | Node of 'a tree * 'a * 'a tree;
fun tree (lo, hi) = if lo > hi then Leaf else
      let val m = (lo + hi) div 2 in Node (tree (lo, m - 1), m, tree (m + 1, hi)) end;
val t1 = tree (1, 500);
val t2 = tree (1, 500);
fun trees 0 acc = acc | trees n acc = trees (n - 1) (if t1 = t2 then acc + 1 else acc);
val l1 = List.tabulate (300, fn i => (i, SOME (Int.toString i)));
val l2 = List.tabulate (300, fn i => (i, SOME (Int.toString i)));
fun lists 0 acc = acc | lists n acc = lists (n - 1) (if l1 = l2 then acc + 1 else acc);
fun find (n, p) = if p = SOME n then 1 else 0;
fun opts 0 acc = acc | opts n acc = opts (n - 1) (acc + find (n, SOME 3));
datatype token = Id of string | Int of int | LParen | RParen | Plus;
val toks = Vector.fromList [LParen, Id "a", Plus, Int 3, RParen];
fun tokens 0 acc = acc
  | tokens n acc = tokens (n - 1) (if Vector.sub (toks, n mod 5) = Plus then acc + 1 else acc);
fun benchmark () = exps 20000 0 + trees 4000 0 + lists 5000 0 + opts 3000000 0 + tokens 5000000 0;
