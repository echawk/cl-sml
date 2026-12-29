(* A theory to try the HOL that t/hol/holbuild.lisp loads: a datatype,
   recursive functions, and proofs by rewriting, arithmetic and first-order
   search.  scripts/hol4 proves it at the end. *)
Theory smoke
Ancestors list arithmetic

Datatype:
  tree = Leaf | Node tree 'a tree
End

Definition flat_def:
  flat Leaf = [] /\
  flat (Node l x r) = flat l ++ [x] ++ flat r
End

Definition mirror_def:
  mirror Leaf = Leaf /\
  mirror (Node l x r) = Node (mirror r) x (mirror l)
End

Theorem flat_mirror:
  !t. flat (mirror t) = REVERSE (flat t)
Proof
  Induct >> simp[flat_def, mirror_def]
QED

Theorem mirror_mirror[simp]:
  !t. mirror (mirror t) = t
Proof
  Induct >> rw[mirror_def]
QED

Theorem sum_odd:
  !n. SUM (GENLIST (\i. 2 * i + 1) n) = n * n
Proof
  Induct >> rw[GENLIST, SUM_SNOC] >> simp[ADD1, SUM_SQUARED]
QED

Theorem between:
  !x y:num. x < y /\ y < x + 2 ==> y = x + 1
Proof
  DECIDE_TAC
QED

Theorem drinker:
  ?x. P x ==> !y. P y
Proof
  metis_tac[]
QED

Theorem computed = EVAL “REVERSE [2 ** 100; 3 * 7; LENGTH [T; F]]”
