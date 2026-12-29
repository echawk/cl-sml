(defpackage #:cl-sml-semantics-tests
  (:use #:cl #:fiveam))

(in-package #:cl-sml-semantics-tests)

(def-suite cl-sml-semantics-suite
  :description "SML97 dynamic semantics of compiled programs: static scoping
of rebound names, Match and Bind, records and tuples")

(in-suite cl-sml-semantics-suite)

(defvar *package-counter* 0)

(defun fresh-sml-package ()
  (let ((name (format nil "SML.SEMANTICS-TEST-~D" (incf *package-counter*))))
    (when (find-package name)
      (delete-package name))
    name))

(defun run-sml (&rest sources)
  "Compile and run each of SOURCES, in order and as separate compilation
units, in a fresh SML package.  Returns what they printed and the package."
  (let ((package (fresh-sml-package)))
    (values (with-output-to-string (*standard-output*)
              (dolist (source sources)
                (eval (cl-sml:compile-sml-program-string source
                                                         :package package))))
            package)))

(defun load-sml (source)
  "Like RUN-SML for one SOURCE, but through LOAD-SML-FILE, which compiles the
generated Lisp with COMPILE-FILE."
  (let ((package (fresh-sml-package))
        (pathname (uiop:with-temporary-file (:pathname p :type "sml" :keep t)
                    p)))
    (unwind-protect
         (progn
           (with-open-file (stream pathname :direction :output
                                            :if-exists :supersede)
             (write-string source stream))
           (values (with-output-to-string (*standard-output*)
                     (handler-bind ((warning #'muffle-warning))
                       (cl-sml:load-sml-file pathname :package package)))
                   package))
      (when (probe-file pathname)
        (delete-file pathname)))))

(defun lines (&rest lines)
  (format nil "~{~A~%~}" lines))

;;; Modules

(test open-several-structures-later-ones-shadow
  (is (string= (lines "B.c" "A.c")
               (run-sml "structure A = struct val c = \"A.c\" end
structure B = struct val c = \"B.c\" end
open A B
val _ = print (c ^ \"\\n\")
structure C = struct
open B A
val d = c
end
val _ = print (C.d ^ \"\\n\")")))
  (is (string= (lines "A.B.x")
               (run-sml "structure A = struct
val x = \"A.x\"
structure B = struct val x = \"A.B.x\" end
end
open A A.B
val _ = print (x ^ \"\\n\")"))))

(test long-constructor-pattern-rejects-nullary-value
  (is (string= (lines "circle 3" "empty")
               (run-sml "structure Shapes = struct
datatype shape = Circle of int | Empty
end
fun describe (Shapes.Circle r) = \"circle \" ^ Int.toString r
  | describe Shapes.Empty = \"empty\"
val _ = print (describe (Shapes.Circle 3) ^ \"\\n\")
val _ = print (describe Shapes.Empty ^ \"\\n\")"))))

(test nested-structure-may-refer-to-the-outer-one-of-its-name
  (is (string= (lines "2")
               (run-sml "structure U = struct
  structure Array = struct val sub = Array.sub end
end
val a = Array.fromList [1, 2, 3]
val _ = print (Int.toString (U.Array.sub (a, 1)) ^ \"\\n\")"))))

;;; Functors are generative: each application evaluates the body afresh.

(test functor-applied-in-functor-body-to-parameter-substructure
  ;; MkCore's result reaches Grammar through its argument's substructure
  ;; (SML-SUBSTRUCTURE of a name inside a named substructure); from
  ;; mlyacc's mkMakeLrTable.
  (let ((program "signature G = sig datatype term = T of int end
signature IG = sig structure Grammar : G end
signature C = sig structure Grammar : G end
structure IntGrammar : IG = struct structure Grammar = struct datatype term = T of int end end
functor MkCore (structure IntGrammar : IG) : C =
  struct open IntGrammar structure Grammar = Grammar end
functor F (structure IntGrammar : IG) =
  struct
    structure Core = MkCore (structure IntGrammar = IntGrammar)
    structure Grammar = Core.Grammar
  end
structure M = F (structure IntGrammar = IntGrammar)
val _ = case M.Grammar.T 3 of M.Grammar.T n => print (Int.toString n ^ \"\\n\")"))
    (is (string= (lines "3") (run-sml program)))
    (is (string= (lines "3") (load-sml program)))))

(test functor-exceptions-are-generative-and-aliases-keep-identity
  ;; Each application declares new exceptions (rule 54); `exception Y = P.X'
  ;; denotes the argument's exception (rule 31).
  (let ((program "signature S = sig exception X end
functor F () = struct exception E of int end
structure A = F () structure B = F ()
structure C : S = struct exception X end
functor G (P : S) = struct exception Y = P.X fun f () = raise Y end
structure GC = G (C)
val r1 = (raise B.E 1) handle A.E n => n | B.E _ => 2
val r2 = (raise C.X) handle GC.Y => 3 | _ => 0
val r3 = (GC.f ()) handle C.X => 4 | _ => 0
val _ = app (fn n => print (Int.toString n ^ \"\\n\")) [r1, r2, r3]"))
    (is (string= (lines "2" "3" "4") (run-sml program)))
    (is (string= (lines "2" "3" "4") (load-sml program)))))

(test functor-applications-have-state-of-their-own
  (let ((program "functor Counter (X : sig val start : int end) = struct
  val r = ref X.start
  fun next () = (r := !r + 1; !r)
  structure Inner = struct fun get () = !r end
end
structure Z = struct val start = 0 end
structure C1 = Counter (Z)
structure C2 = Counter (struct val start = 100 end)
val _ = print (Int.toString (C1.next ()) ^ \"\\n\")
val _ = print (Int.toString (C1.next ()) ^ \"\\n\")
val _ = print (Int.toString (C2.next ()) ^ \"\\n\")
val _ = print (Int.toString (C1.Inner.get ()) ^ \"\\n\")
val _ = print (Int.toString (!C2.r) ^ \"\\n\")"))
    (is (string= (lines "1" "2" "101" "2" "101") (run-sml program)))
    (is (string= (lines "1" "2" "101" "2" "101") (load-sml program))))
  ;; A functor declared by an earlier compilation unit, applied twice in
  ;; a functor body.
  (multiple-value-bind (output package)
      (run-sml "functor Cell () = struct val r = ref 0 fun bump () = (r := !r + 1; !r) end"
               "functor Pair () = struct structure A = Cell () structure B = Cell () end
structure P = Pair ()
val _ = (P.A.bump (); P.A.bump ())
val _ = print (Int.toString (P.A.bump ()) ^ \" \" ^ Int.toString (P.B.bump ()) ^ \"\\n\")")
    (is (string= (lines "3 1") output))
    (is (= 4 (funcall (cl-sml:sml-value "P.A.bump" package) (cl-sml::sml-unit))))))

(test functor-applications-have-exceptions-of-their-own
  (is (string= (lines "A.E 1" "B.E 2" "G1.X" "Y.E")
               (run-sml "functor F () = struct exception E of int fun raiseIt n = raise E n end
structure A = F ()
structure B = F ()
fun test f = (f (); \"none\")
  handle B.E n => \"B.E \" ^ Int.toString n | A.E n => \"A.E \" ^ Int.toString n
val _ = print (test (fn () => A.raiseIt 1) ^ \"\\n\")
val _ = print (test (fn () => B.raiseIt 2) ^ \"\\n\")
functor G () = struct exception X fun boom () = raise X end
structure G1 = G ()
structure G2 = G ()
val _ = print (((G1.boom (); \"none\") handle G2.X => \"G2.X\" | G1.X => \"G1.X\") ^ \"\\n\")
functor H (X : sig exception E end) = struct fun boom () = raise X.E end
structure Y = struct exception E end
structure HY = H (Y)
val _ = print (((HY.boom (); \"none\") handle Y.E => \"Y.E\") ^ \"\\n\")"))))

(test functor-applications-have-datatype-constructors-of-their-own
  (multiple-value-bind (output package)
      (run-sml "functor F () = struct
  datatype t = C | D of int
  fun isC C = true | isC _ = false
  fun get (D n) = n | get C = 0
end
structure A = F ()
structure B = F ()
open B
val _ = print (Int.toString (A.get (A.D 3) + get (D 4)) ^ \"\\n\")
val _ = print (Bool.toString (A.isC A.C) ^ \" \" ^ Bool.toString (A.C = A.C) ^ \"\\n\")
val _ = print ((case B.D 5 of B.D n => Int.toString n | B.C => \"C\") ^ \"\\n\")")
    (is (string= (lines "7" "true true" "5") output))
    ;; The instances' constructors differ (only an ill-typed program could
    ;; tell them apart).
    (is (not (eq (cl-sml:sml-value "A.C" package) (cl-sml:sml-value "B.C" package))))
    (is (not (funcall (cl-sml:sml-value "A.isC" package)
                      (cl-sml:sml-value "B.C" package))))))

;;; Match and Bind

(test failed-matches-raise-match
  (is (string= (lines "Match" "7" "~1" "match2" "explicit match")
               (run-sml "fun p s = print (s ^ \"\\n\")
val _ = p ((case [1] of [] => \"e\") handle Match => \"Match\")
val _ = p (Int.toString ((fn 0 => 1) 2 handle Match => 7))
fun partial (SOME x) = x
val _ = p (Int.toString (partial NONE handle Match => ~1))
fun f x = case x of [] => \"empty\"
val _ = p ((f [1]) handle Match => \"match2\")
val _ = p ((raise Match) handle Bind => \"wrong\" | Match => \"explicit match\")")))
  ;; A literal case without a default rule.
  (is (string= (lines "match")
               (run-sml "val _ = print (((case 3 of 1 => \"one\" | 2 => \"two\") handle Match => \"match\") ^ \"\\n\")"))))

(test failed-bindings-raise-bind
  (is (string= (lines "1" "0" "bind" "bind2")
               (run-sml "fun p s = print (s ^ \"\\n\")
val _ = p (Int.toString (let val SOME y = (NONE : int option) in 0 end handle Bind => 1))
val _ = p (Int.toString (let val (x :: _) = ([] : int list) in x end handle Bind => 0))
val _ = p ((let val 1 = 2 in \"no\" end) handle Bind => \"bind\")
val _ = p ((let val (a, 0) = (1, 1) in \"no\" end) handle Bind => \"bind2\")")))
  (signals cl-sml::sml-raised-exception
    (run-sml "val [x] = [] : int list"))
  (is (string= "Bind"
               (handler-case (progn (run-sml "val [x] = [] : int list") nil)
                 (cl-sml::sml-raised-exception (condition)
                   (cl-sml::sml-exception-name
                    (cl-sml::sml-exception-value condition)))))))

(test val-rec-rebinding-a-constructor-raises-bind
  ;; Rule 26 makes the names variables; rule 126 matches the pattern in the
  ;; outer environment, where the constructor does not match the function
  ;; (HaMLet test valrec).
  (is (string= (lines "7" "bind" "bind" "bind" "5")
               (run-sml "fun p s = print (s ^ \"\\n\")
val rec NONE as f = fn x => x
val _ = p (Int.toString (f 3 + NONE 4))
val _ = p ((let val rec LESS = fn x => x in \"no\" end) handle Bind => \"bind\")
val _ = p ((let val rec g = fn x => x and GREATER = fn x => x in \"no\" end)
           handle Bind => \"bind\")
exception E
fun h () = let val rec E = fn x => x in \"no\" end
val _ = p (h () handle Bind => \"bind\")
val x = (let val rec SOME = fn x => x val SOME = 5 in SOME end) handle Bind => 5
val _ = p (Int.toString x)")))
  (signals error (run-sml "val rec nil = fn x => x"))
  (signals cl-sml::sml-raised-exception (run-sml "val rec LESS = fn x => x")))

;;; A structure declared inside an expression is evaluated each time the
;;; expression is: its members belong to that evaluation.

(test let-structures-are-evaluated-afresh
  (is (string= (lines "1 2" "3 21 0 ~1" "1 2 6 8 10 12 14 16 9 10 11 12 27 29 7")
               (run-sml "fun mkc n = let structure S = struct val k = n fun get () = k end in S.get end
val a = mkc 1  val b = mkc 2
val _ = print (Int.toString (a ()) ^ \" \" ^ Int.toString (b ()) ^ \"\\n\")
fun mko n = let structure S = struct val k = n structure T = struct val j = k + 1 end
                                     exception E end
                open S
            in (fn () => k + T.j, fn () => (raise E) : int, fn f => (f () handle S.E => 0)) end
val (a, ra, ha) = mko 1
val (b, rb, hb) = mko 10
val _ = print (Int.toString (a ()) ^ \" \" ^ Int.toString (b ()) ^ \" \"
               ^ Int.toString (ha ra) ^ \" \" ^ Int.toString ((hb ra) handle _ => ~1) ^ \"\\n\")
signature SIG = sig val get : unit -> int val add : int * int -> int end
functor F (X : sig val k : int end) = struct val k2 = X.k * 2 fun get () = k2 end
fun opq n = let structure S :> SIG = struct val k = n fun get () = k fun add (a, b) = a + b + k end
            in S.get end
fun trn n = let structure S : SIG = struct val k = n fun get () = k fun add (a, b) = a + b + k end
            in fn () => S.add (S.get (), 0) end
fun app n = let structure A = struct val k = n end
                structure R = F (A)
            in R.get end
fun app2 n = let structure R = F (struct val k = n end) in R.get end
fun loc n = let local structure S = struct val k = n end in fun g () = S.k end in g end
fun dt n = let structure D = struct datatype t = A of int | B fun mk () = A n
                                    fun un (A x) = x | un B = 0 end
           in fn () => D.un (D.mk ()) end
fun nest n = let structure S = struct structure T = struct val v = n end val w = T.v + 1 end
                 structure U = S.T
             in fn () => U.v + S.w end
local structure L = struct val z = 7 end in val lz = L.z end
val r = [opq 1, opq 2, trn 3, trn 4, app 5, app 6, app2 7, app2 8, loc 9, loc 10,
         dt 11, dt 12, nest 13, nest 14]
val _ = print (String.concatWith \" \" (map (fn f => Int.toString (f ())) r)
               ^ \" \" ^ Int.toString lz ^ \"\\n\")"))))

(test unhandled-exception-propagates-through-handle
  (is (string= (lines "outer")
               (run-sml "exception A
exception B
val _ = print (((raise A) handle B => \"inner\") handle A => \"outer\")
val _ = print \"\\n\""))))

(test primitives-raise-initial-basis-exceptions
  ;; Rebinding the names does not change what the primitives raise.
  (is (string= (lines "initial Div" "initial Match")
               (run-sml "exception InitialDiv = Div
exception InitialMatch = Match
exception Div
exception Match
val _ = print ((Int.toString (1 div 0); \"none\") handle Div => \"new Div\" | InitialDiv => \"initial Div\")
val _ = print \"\\n\"
val _ = print (((fn 0 => \"none\") 1) handle Match => \"new Match\" | InitialMatch => \"initial Match\")
val _ = print \"\\n\""))))

(test repl-reports-uncaught-match-and-continues
  (let ((output (make-string-output-stream))
        (error-output (make-string-output-stream)))
    (cl-sml:repl :input (make-string-input-stream
                         (format nil "(fn 0 => 1) 2;~%val [x] = [] : int list;~%1 + 1;~%:quit~%"))
                 :output output
                 :error-output error-output
                 :prompt nil
                 :package (fresh-sml-package))
    (let ((errors (get-output-stream-string error-output)))
      (is (search "uncaught exception Match" errors))
      (is (search "uncaught exception Bind" errors)))
    (is (search "val it = 2" (get-output-stream-string output)))))

;;; Records and tuples

(test record-fields-are-evaluated-in-source-order
  (is (string= "ba" (run-sml "val r = {b = print \"b\", a = print \"a\"}")))
  (is (string= (lines "abc" "123" "xy")
               (run-sml "fun t s v = (print s; v)
val _ = (t \"a\" 1, t \"b\" 2, t \"c\" 3)
val _ = print \"\\n\"
val _ = {zed = t \"1\" 1, alpha = t \"2\" 2, mid = t \"3\" 3}
val _ = print \"\\n\"
val _ = {2 = t \"x\" 0, 1 = t \"y\" 0}
val _ = print \"\\n\""))))

(test tuples-are-records-with-numeric-labels
  (is (string= (lines "true" "true" "5" "15" "19" "ab" "3" "12" "11" "true" "7")
               (run-sml "fun p n = print (Int.toString n ^ \"\\n\")
fun b x = print ((if x then \"true\" else \"false\") ^ \"\\n\")
val _ = b ({1 = 1, 2 = 2} = (1, 2))
val _ = b ((3, 4) = {2 = 4, 1 = 3})
val _ = p (#1 {1 = 5, 2 = 6})
val {1 = x, 2 = y} = (7, 8)
val _ = p (x + y)
val (q, r) = {1 = 9, 2 = 10}
val _ = p (q + r)
val t = {2 = \"b\", 1 = \"a\"}
val _ = print (#1 t ^ #2 t ^ \"\\n\")
val _ = p (case (1, 2) of {1 = a, 2 = b'} => a + b')
val _ = p (case {1 = 3, 2 = 4} of (a, b') => a * b')
fun fst ({1 = a, ...} : int * int) = a
val _ = p (fst (11, 12))
val _ = b ({} = ())
val _ = p (case () of {} => 7)"))))

(test one-field-numeric-record-is-not-a-tuple
  (is (string= (lines "4")
               (run-sml "val r = {1 = 4}
val _ = print (Int.toString (#1 r) ^ \"\\n\")"))))

;;; Static scoping of top-level rebindings

(test top-level-rebinding-does-not-change-earlier-code
  (is (string= (lines "1" "20" "10" "21" "8" "7" "new" "12")
               (run-sml "fun p n = print (Int.toString n ^ \"\\n\")
val x = 1
fun getx () = x
val x = 2
val _ = p (getx ())
val y = 10
val f = let val y = 20 in fn () => y end
val _ = p (f ())
val _ = p y
fun g z = let val y = z in fn () => y end
val g1 = g 1
val g2 = g 2
val _ = p (g1 () + g2 () * 10)
fun shadow n = let val n = n + 1 in let val n = n * 2 in n end end
val _ = p (shadow 3)
datatype k = K of int
fun unK (K n) = n
val old = K 7
datatype k = K of string
val _ = p (unK old)
val _ = print ((case K \"new\" of K s => s) ^ \"\\n\")
fun h () = 1
val h1 = h
fun h () = 2
val _ = p (h1 () * 10 + h ())"))))

(test rebinding-across-compilation-units
  ;; Each string is compiled and run on its own, like REPL phrases or `use'd
  ;; files loaded into one package.
  (multiple-value-bind (output package)
      (run-sml "val x = 1"
               "fun getx () = x"
               "val x = 2"
               "fun f () = 1 fun g () = f ()"
               "fun f () = 2"
               "val _ = print (Int.toString (getx () * 100 + g () * 10 + f ()) ^ \"\\n\")")
    (is (string= (lines "112") output))
    ;; The package's symbol is the newest binding, for Common Lisp.
    (is (= 2 (cl-sml:sml-value "x" package)))
    (is (= 2 (funcall (cl-sml:sml-function "f" package) (cl-sml::sml-unit))))))

(test simultaneous-val-and
  (is (string= (lines "21" "18" "6" "2")
               (run-sml "fun p n = print (Int.toString n ^ \"\\n\")
val x = 1
val x = 2 and y = x
val _ = p (x * 10 + y)
val a = 5 and b = 6 and c = 7
val _ = p (a + b + c)
val (m, n) = (1, 2) and k = 3
val _ = p (m + n + k)
val f = fn () => x
val x = 100
val _ = p (f ())")))
  (is (string= (lines "21")
               (run-sml "val r = let val x = 1 in let val x = 2 and y = x in x * 10 + y end end
val _ = print (Int.toString r ^ \"\\n\")"))))

(test exception-declarations-are-generative-at-top-level
  (is (string= (lines "old" "new")
               (run-sml "exception E
val old = (fn () => raise E) : unit -> unit
exception E
val _ = print (((old (); \"\") handle E => \"new\" | _ => \"old\") ^ \"\\n\")
val _ = print (((raise E) handle E => \"new\" | _ => \"old\") ^ \"\\n\")")))
  (is (string= (lines "old")
               (run-sml "exception E"
                        "val old = (fn () => raise E) : unit -> unit"
                        "exception E"
                        "val _ = print (((old (); \"\") handle E => \"new\" | _ => \"old\") ^ \"\\n\")"))))

(test structure-rebinding-does-not-change-earlier-code
  (is (string= (lines "1" "10" "20")
               (run-sml "structure S = struct
val x = 1
fun get () = x
end
val g = S.get
structure S = struct
val x = 2
fun get () = x
end
val _ = print (Int.toString (g ()) ^ \"\\n\")
structure T = struct val v = 10 end
fun getV () = T.v
structure T = struct val v = 20 end
val _ = print (Int.toString (getV ()) ^ \"\\n\")
val _ = print (Int.toString T.v ^ \"\\n\")"))))

(test let-binders-are-lexical-after-top-level-binding
  ;; A `use'd file binding a name that an earlier unit bound at top level.
  (is (string= (lines "20" "10")
               (run-sml "val y = 10"
                        "val f = let val y = 20 in fn () => y end
val _ = print (Int.toString (f ()) ^ \"\\n\")
val _ = print (Int.toString y ^ \"\\n\")"))))

(test rebinding-through-load-sml-file
  (is (string= (lines "1" "2")
               (load-sml "val x = 1
fun getx () = x
val x = 2
val _ = print (Int.toString (getx ()) ^ \"\\n\")
val _ = print (Int.toString x ^ \"\\n\")"))))

(test repl-rebinding-is-static
  (let ((output (make-string-output-stream))
        (error-output (make-string-output-stream)))
    (cl-sml:repl :input (make-string-input-stream
                         (format nil "val x = 1;~%fun getx () = x;~%val x = 2;~%getx ();~%x;~%val x : int = raise Fail \"no\";~%x;~%:quit~%"))
                 :output output
                 :error-output error-output
                 :prompt nil
                 :package (fresh-sml-package))
    (let ((text (get-output-stream-string output)))
      (is (search "val it = 1" text))
      (is (= 2 (count-matches "val it = 2" text))))
    (is (search "uncaught exception Fail" (get-output-stream-string error-output)))))

(defun count-matches (needle haystack)
  (loop for start = (search needle haystack) then (search needle haystack :start2 (1+ start))
        while start
        count t))

;;; SML identifiers named like COMMON-LISP symbols

(defparameter *common-lisp-named-identifiers*
  "val T = 1
fun list x = x
val nil' = 2
structure S = struct val car = 3 val NIL = 4 val PI = 5 end
datatype d = CAR | LIST of int
fun f CAR = 0 | f (LIST n) = n
val _ = print (Int.toString (T + list 10 + nil' + S.car + S.NIL + S.PI + f (LIST 100) + f CAR) ^ \"\\n\")
val t = let val T = 7 val NIL = 8 in T + NIL end
val _ = print (Int.toString t ^ \"\\n\")
fun g () = let val T = 5 in T + 1 end
val _ = print (Int.toString (g ()) ^ \"\\n\")
val h = fn x => let datatype t = T of int in case T x of T y => y end
val _ = print (Int.toString (h 42) ^ \"\\n\")
abstype a = A of int with fun mk x = A x fun get (A x) = x end
val _ = print (Int.toString (get (mk 3)) ^ \"\\n\")
functor F () = let datatype t = T in struct val x = T end end
structure F = F ()
val _ = print (if F.x = F.x then \"true\\n\" else \"false\\n\")
exception T
val _ = print ((raise T) handle T => \"T\\n\")")

(test identifiers-named-like-common-lisp-symbols
  (let ((expected (lines "125" "15" "6" "42" "3" "true" "T")))
    (is (string= expected (run-sml *common-lisp-named-identifiers*)))
    (is (string= expected (load-sml *common-lisp-named-identifiers*)))))

(test later-let-bindings-shadow-earlier-ones
  (is (string= (lines "3" "11" "5")
               (run-sml "fun f r = let val {a, b} = r val a = a + b in a end
val _ = print (Int.toString (f {a = 1, b = 2}) ^ \"\\n\")
val g = let val x = 1 local val x = 10 in val y = x + 1 end in y end
val _ = print (Int.toString g ^ \"\\n\")
val h = let local val x = 2 in val x = x + 3 end in x end
val _ = print (Int.toString h ^ \"\\n\")"))))

;;; The Basis Library, which every package sees (src/basis/).

(test basis-is-visible-and-programs-shadow-it-locally
  (is (string= (lines "3" "Empty" "LESS" "2" "1")
               (run-sml "val _ = print (Int.toString (List.length [1, 2, 3]) ^ \"\\n\")
val _ = print ((Int.toString (hd [])) handle Empty => \"Empty\\n\")
val _ = print (case Int.compare (1, 2) of LESS => \"LESS\\n\" | _ => \"other\\n\")
structure List = struct fun length _ = 2 end
val _ = print (Int.toString (List.length [1]) ^ \"\\n\")"
                        "val _ = print (Int.toString (length [1]) ^ \"\\n\")")))
  ;; The program's List did not replace the basis's.
  (is (string= (lines "1")
               (run-sml "val _ = print (Int.toString (List.length [1]) ^ \"\\n\")"))))

(test int-arithmetic-raises-overflow
  (is (string= (lines "Overflow" "Overflow" "Overflow" "Overflow" "Div" "4611686018427387903")
               (run-sml "fun t f = print ((Int.toString (f ()); \"none\\n\") handle Overflow => \"Overflow\\n\" | Div => \"Div\\n\")
val mx = valOf Int.maxInt
val _ = t (fn () => mx + 1)
val _ = t (fn () => valOf Int.minInt - 1)
val _ = t (fn () => mx * 2)
val _ = t (fn () => floor 1E30)
val _ = t (fn () => Int.quot (1, 0))
val _ = print (Int.toString mx ^ \"\\n\")"))))

(defparameter *int-overflow-boundaries*
  "fun t f = print ((Int.toString (f ()) ^ \"\\n\") handle Overflow => \"Overflow\\n\" | Div => \"Div\\n\")
val mx = valOf Int.maxInt
val mn = valOf Int.minInt
fun add (x : int, y) = x + y
fun sub (x : int, y) = x - y
fun mul (x : int, y) = x * y
fun neg (x : int) = ~x
val _ = t (fn () => mx + 1)
val _ = t (fn () => add (mx, 1))
val _ = t (fn () => mn - 1)
val _ = t (fn () => sub (mn, 1))
val _ = t (fn () => ~mn)
val _ = t (fn () => neg mn)
val _ = t (fn () => abs mn)
val _ = t (fn () => mn div ~1)
val _ = t (fn () => Int.quot (mn, ~1))
val _ = t (fn () => mx * 2)
val _ = t (fn () => mul (3037000500, 3037000500))
val _ = t (fn () => mul (mn, ~1))
val _ = t (fn () => mx * ~1)
val _ = t (fn () => mn + 0)
val _ = t (fn () => mx - 0)
val _ = t (fn () => add (mx, mn))
val _ = t (fn () => ~ (mn + 1))
val _ = t (fn () => abs (mn + 1))
val _ = t (fn () => mn div 1)
val _ = t (fn () => mn mod ~1)
val _ = t (fn () => mul (2147483648, 2147483647))
val _ = t (fn () => foldl (op +) 0 [mx, 1])
val _ = t (fn () => foldl (op * ) 1 [mn, ~1])"
  "Int arithmetic at the edges of Int's range: each line is Overflow or
the exact result.")

(defparameter *int-overflow-boundary-results*
  (list "Overflow" "Overflow" "Overflow" "Overflow" "Overflow" "Overflow" "Overflow"
        "Overflow" "Overflow" "Overflow" "Overflow" "Overflow"
        "~4611686018427387903" "~4611686018427387904" "4611686018427387903" "~1"
        "4611686018427387903" "4611686018427387903" "~4611686018427387904" "0"
        "4611686016279904256" "Overflow" "Overflow"))

(test int-overflow-at-the-boundaries
  ;; With the checker, `+' and friends are specialised at int; without it
  ;; (plain mode) the generic operations must raise Overflow just the same.
  (is (string= (apply #'lines *int-overflow-boundary-results*)
               (run-sml *int-overflow-boundaries*)))
  (is (string= (apply #'lines *int-overflow-boundary-results*)
               (let ((cl-sml:*sml-type-checker* nil))
                 (run-sml *int-overflow-boundaries*))))
  (is (string= (apply #'lines *int-overflow-boundary-results*)
               (load-sml *int-overflow-boundaries*))))

(defparameter *specialised-operations*
  "fun say s = print (s ^ \"\\n\")
fun b x = say (Bool.toString x)
val nan = 0.0 / 0.0
val big = 1E308
fun lt (x : real, y) = x < y
fun ge (x : real, y) = x >= y
val _ = b (nan < 1.0 orelse nan >= 1.0 orelse nan > 1.0 orelse nan <= 1.0)
val _ = b (if lt (nan, 1.0) then true else ge (nan, 1.0))
val _ = b (Real.isFinite (big * 10.0))
val _ = say (Real.toString (big * 10.0 - big * 10.0))
val _ = say (Real.toString (~ (big * 10.0)))
val _ = say (Real.toString (abs (~ big * 10.0)))
val _ = say (Real.toString (1.0 / 0.0))
val _ = say (Real.toString (2.5 * 2.0 + 1.0 / 4.0 - 0.25))
val _ = b (big * 10.0 > big)
val w : word = 0wx3FFFFFFFFFFFFFFF
val _ = say (Word.toString (w + 0w1))
val _ = say (Word.toString (w * w))
val _ = say (Word.toString (0w0 - 0w1))
val _ = say (Word8.toString (0w255 + 0w1 : Word8.word))
val _ = say (Word8.toString (0w16 * 0w17 : Word8.word))
val _ = say (Word64.toString (0wxFFFFFFFFFFFFFFFF * 0w3 : Word64.word))
val _ = b (w > 0w1 andalso (0w255 : Word8.word) >= 0w255)
datatype color = Red | Green | Blue
datatype shape = Dot | Circle of int
val r = ref 1
val r' = ref 1
val _ = b (\"abc\" = \"ab\" ^ \"c\" andalso \"abc\" <> \"abd\")
val _ = b (#\"a\" = #\"a\" andalso #\"a\" <> #\"b\")
val _ = b (Blue = Blue andalso Red <> Green)
val _ = b (Circle 1 = Circle 1 andalso Dot <> Circle 2)
val _ = b (r = r andalso r <> r' andalso !r = !r')
val _ = b (0w5 = 0w5 andalso (0w5 : Word8.word) <> 0w6)
val _ = b (IntInf.pow (2, 100) = IntInf.pow (2, 100) andalso IntInf.pow (2, 64) <> 0)
val _ = b (true = true andalso true <> false andalso LESS <> GREATER)
val _ = b ([1, 2] = [1, 2] andalso (1, \"a\") <> (1, \"b\"))
val _ = b (SOME Red = SOME Red andalso NONE <> SOME Blue)"
  "Operations the compiler specialises by type, at their edges.")

(defparameter *specialised-operation-results*
  (list "false" "false" "false" "nan" "~inf" "inf" "inf" "5.0" "true"
        "0" "1" "3FFFFFFFFFFFFFFF" "0" "10" "FFFFFFFFFFFFFFFD" "true"
        "true" "true" "true" "true" "true" "true" "true" "true" "true" "true"))

(test specialised-operations-agree-with-generic-ones
  ;; Reals: no traps, NaN compares false.  Words wrap at their size.
  ;; Equality: EQL, EQ, STRING= or structural, by type (ROADMAP 13, 14).
  (is (string= (apply #'lines *specialised-operation-results*)
               (run-sml *specialised-operations*)))
  (is (string= (apply #'lines *specialised-operation-results*)
               (load-sml *specialised-operations*))))

(test real-to-string-is-gen-12
  (is (string= (lines "1.0" "0.333333333333" "10000000000.0" "1E22" "~2.5" "3.142")
               (run-sml "fun p r = print (r ^ \"\\n\")
val _ = p (Real.toString 1.0)
val _ = p (Real.toString (1.0 / 3.0))
val _ = p (Real.toString 1E10)
val _ = p (Real.toString 1E22)
val _ = p (Real.toString ~2.5)
val _ = p (Real.fmt (StringCvt.FIX (SOME 3)) 3.14159)"))))

(test equality-is-structural-except-for-references
  (is (string= (lines "true" "false" "true")
               (run-sml "fun b x = print ((if x then \"true\" else \"false\") ^ \"\\n\")
val _ = b (vector [1, 2] = vector [1, 2])
val _ = b (Array.fromList [1] = Array.fromList [1])
val a = Array.fromList [1]
val _ = b (a = a)"))))

(test intinf-and-sized-integers
  (is (string= (lines "1267650600228229401496703205376" "Overflow" "FFFFFFFFFFFFFFFF")
               (run-sml "val _ = print (IntInf.toString (IntInf.pow (IntInf.fromInt 2, 100)) ^ \"\\n\")
val _ = print ((Int32.toString (Int32.+ (valOf Int32.maxInt, Int32.fromInt 1))) handle Overflow => \"Overflow\\n\")
val _ = print (Word64.toString (Word64.fromInt ~1) ^ \"\\n\")"))))

(test large-int-is-intinf
  ;; LargeInt = IntInf (as in Poly/ML and MLton): toLarge never overflows.
  (is (string= (lines "true" "4611686018427387904" "Overflow" "18446744073709551615"
                      "4611686018427387904" "1000000000000000000000")
               (run-sml "fun say s = print (s ^ \"\\n\")
val big : LargeInt.int = IntInf.pow (2, 62)
val _ = say (Bool.toString (LargeInt.toString big = IntInf.toString big))
val _ = say (LargeInt.toString (LargeInt.+ (Int.toLarge (valOf Int.maxInt), 1)))
val _ = say (Int.toString (Int.fromLarge big) handle Overflow => \"Overflow\")
val _ = say (IntInf.toString (Word64.toLargeInt (Word64.fromInt ~1)))
val _ = say (IntInf.toString (Real.toLargeInt IEEEReal.TO_NEAREST 4.611686018427387904E18))
val _ = say (IntInf.toString (Time.toNanoseconds (Time.fromSeconds (IntInf.pow (10, 12)))))"))))

(test val-rec-layered-pattern
  ;; `rec' binds every variable of a layered pattern to the function
  ;; (Definition rule 26; HaMLet test valrec).
  (let ((program "val rec c : int -> int as d = fn 0 => 0 | n => d (n - 1) + 2
val _ = print (Int.toString (c 3) ^ \" \" ^ Int.toString (d 4) ^ \"\\n\")"))
    (is (string= (lines "6 8") (run-sml program)))
    (is (string= (lines "6 8") (load-sml program)))))

(test word-scan-prefix-without-digits
  ;; Basis WORD: "0wx" with no hex digit after it scans as 0 (it raised
  ;; Div), and "0wx" is a prefix only in hexadecimal.
  (is (string= (lines "0" "0" "A" "NONE" "B" "0")
               (run-sml "fun say w = print ((case w of NONE => \"NONE\" | SOME w => Word.toString w) ^ \"\\n\")
val _ = app say [Word.fromString \"0wx\", Word.fromString \"0w\", Word.fromString \"0xa\",
                 Word.fromString \"g\",
                 StringCvt.scanString (Word.scan StringCvt.DEC) \" \\t11\",
                 StringCvt.scanString (Word.scan StringCvt.DEC) \"0wx1\"]"))))

(test date-structure
  ;; Date (Basis DATE): calendar, normalisation, fmt, scan, time round trips.
  (is (string= (lines "Wed Mar 08 19:06:45 1995"
                      "1995-03-08 19:06:45 Wed Wednesday Mar March 067 10 10 3 PM 07 95 UTC"
                      "794689605" "Sat Mar 02 01:00:00 2024 61 Sat Mar" "Wed Mar 08 19:06:45 1995"
                      "LESS EQUAL" "true true" "Wed Dec 31 23:59:59 1969" "NONE")
               (run-sml "fun say s = print (s ^ \"\\n\")
val d = Date.fromTimeUniv (Time.fromSeconds 794689605)
val _ = say (Date.toString d)
val _ = say (Date.fmt \"%Y-%m-%d %H:%M:%S %a %A %b %B %j %U %W %w %p %I %y %Z\" d)
val _ = say (IntInf.toString (Time.toSeconds (Date.toTime d)))
val d2 = Date.date {year = 2024, month = Date.Feb, day = 30, hour = 25, minute = 0,
                    second = 0, offset = SOME Time.zeroTime}
val _ = say (Date.toString d2 ^ \" \" ^ Int.toString (Date.yearDay d2) ^ \" \"
             ^ Date.fmt \"%a\" d2 ^ \" \" ^ (if Date.month d2 = Date.Mar then \"Mar\" else \"?\"))
val d3 = valOf (Date.fromString \" Wed Mar 08 19:06:45 1995 rest\")
val _ = say (Date.toString d3)
fun ord LESS = \"LESS\" | ord EQUAL = \"EQUAL\" | ord GREATER = \"GREATER\"
val _ = say (ord (Date.compare (d, d2)) ^ \" \" ^ ord (Date.compare (d, d3)))
val now = Time.fromSeconds (Time.toSeconds (Time.now ()))
val l = Date.fromTimeLocal now
val _ = say (Bool.toString (Date.toTime l = now) ^ \" \"
             ^ Bool.toString (Date.offset l = NONE andalso isSome (Date.isDst l)))
val _ = say (Date.toString (Date.fromTimeUniv (Time.fromSeconds ~1)))
val _ = say (case Date.fromString \"Xyz Mar 08 19:06:45 1995\" of NONE => \"NONE\" | SOME _ => \"SOME\")"))))

;;; The IR simplifier (docs/IR.md) must not change what programs do.

(defun run-sml-both-ways (&rest sources)
  "What SOURCES print with the IR simplifier on, after checking that they
print the same with it off and with the IR off."
  (let ((simplified (apply #'run-sml sources)))
    (is (string= simplified
                 (let ((cl-sml:*sml-ir-simplify* nil)) (apply #'run-sml sources))))
    (is (string= simplified
                 (let ((cl-sml:*sml-ir* nil)) (apply #'run-sml sources))))
    simplified))

(test ir-inlining-keeps-static-scoping
  ;; g inlines f, which is rebound later: g still sees the first f.
  (is (string= "4 30 4"
               (run-sml-both-ways
                "fun f x = x + 1
fun g y = f y
val a = g 3
fun f x = x * 10
val _ = print (Int.toString a ^ \" \" ^ Int.toString (f 3) ^ \" \" ^ Int.toString (g 3))")))
  ;; The same across compilation units.
  (is (string= "4"
               (run-sml-both-ways "fun f x = x + 1  fun g y = f y"
                                  "fun f x = x * 10  val _ = print (Int.toString (g 3))"))))

(test ir-simplifier-keeps-effects-and-exceptions
  (is (string= "ab 3 Overflow Div 7 12 true"
               (run-sml-both-ways
                "fun twice f x = f (f x)
val r = ref \"\"
fun note s = (r := !r ^ s; 1)
val n = (fn (x, y) => x + y) (note \"a\", note \"b\") + 1
val _ = print (!r ^ \" \" ^ Int.toString n ^ \" \")
val _ = print ((Int.toString (valOf Int.maxInt + 1)) handle Overflow => \"Overflow \")
val _ = print ((Int.toString (1 div 0)) handle Div => \"Div \")
val _ = print (Int.toString (let val p = (3, 4) in #1 p + #2 p end) ^ \" \")
val _ = print (Int.toString (twice (fn x => x * 2) 3) ^ \" \")
val _ = print (Bool.toString (not (1 > 2)))"))))

(test ir-opens-basis-primitives
  (is (string= "6 2 0 1 98 c true"
               (run-sml-both-ways
                "val w = Word.xorb (0w5, 0w3)
val s = Word.<< (0w1, 0w1)
val z = Word.>> (0w1, Word.fromInt Word.wordSize)
val o1 = Word.toInt (Word.andb (0w13, 0w1))
val _ = print (Word.toString w ^ \" \" ^ Word.toString s ^ \" \" ^ Word.toString z
               ^ \" \" ^ Int.toString o1 ^ \" \" ^ Int.toString (Char.ord (String.sub (\"abc\", 1)))
               ^ \" \" ^ String.str (Char.chr 99) ^ \" \")
val _ = print (Bool.toString ((String.sub (\"abc\", 5); false) handle Subscript => true))"))))

(test ir-folding-does-not-hide-overflow
  (is (string= "Overflow Overflow 0w3"
               (run-sml-both-ways
                "val _ = print ((Int.toString (4611686018427387903 + 1)) handle Overflow => \"Overflow \")
val _ = print ((Int.toString (~4611686018427387904 - 1 * 1)) handle Overflow => \"Overflow \")
val _ = print (\"0w\" ^ Word.toString (0w4611686018427387903 + 0w4))"))))

;;; Decision trees (ROADMAP item 11) must match as trivia did.

(defun run-sml-with-and-without-trees (&rest sources)
  "What SOURCES print with matches compiled to decision trees, after
checking that they print the same when compiled by trivia."
  (let ((trees (apply #'run-sml sources)))
    (is (string= trees
                 (let ((cl-sml:*sml-decision-trees* nil)) (apply #'run-sml sources))))
    trees))

(test decision-trees-nested-and-overlapping-rules
  (is (string= "R B 3 2 1 0 9 a ok "
               (run-sml-with-and-without-trees
                "datatype color = R | B
datatype tree = E | T of color * tree * int * tree
fun p s = print (s ^ \" \")
fun balance (B, T (R, T (R, a, x, b), y, c), z, d) = T (R, T (B, a, x, b), y, T (B, c, z, d))
  | balance (B, a, x, T (R, b, y, T (R, c, z, d))) = T (R, T (B, a, x, b), y, T (B, c, z, d))
  | balance (color, a, x, b) = T (color, a, x, b)
fun col (T (R, _, _, _)) = \"R\" | col _ = \"B\"
val t = balance (B, T (R, T (R, E, 1, E), 2, E), 3, E)
val _ = p (col t)
val _ = p (case t of T (_, l, _, _) => col l | E => \"E\")
fun f (_, _, 0) = 0 | f (0, _, _) = 1 | f (_, 0, _) = 2 | f _ = 3
val _ = p (Int.toString (f (1, 1, 1)))
val _ = p (Int.toString (f (1, 0, 1)))
val _ = p (Int.toString (f (0, 0, 1)))
val _ = p (Int.toString (f (0, 0, 0)))
fun g (x :: _ :: _, _) = x | g ([x], y) = x + y | g ([], y) = y
val _ = p (Int.toString (g ([4], 5)))
fun h (#\"a\", \"x\") = \"a\" | h (_, \"y\") = \"y\" | h (c, _) = String.str c
val _ = p (h (#\"a\", \"x\"))
fun k {a = 1, b} = b | k {b = \"q\", ...} = \"q\" | k {a, ...} = \"ok\"
val _ = p (k {a = 2, b = \"r\"})"))))

(test decision-trees-exceptions-refs-and-layers
  (is (string= "E1 F 2 G other 5 (1,2) Match Bind Match "
               (run-sml-with-and-without-trees
                "fun p s = print (s ^ \" \")
exception E of int
exception F = E
fun mk () = let exception G in (G, fn G => \"G\" | _ => \"other\") end
val (g1, test1) = mk ()
val (g2, _) = mk ()
fun e (E 1) = \"E1\" | e (F n) = Int.toString n | e _ = \"?\"
val _ = p (e (E 1))
val _ = p ((raise F 3) handle E 1 => \"no\" | F _ => \"F\")
val _ = p (e (F 2))
val _ = p (test1 g1)
val _ = p (test1 g2)
fun r (ref 0) = 0 | r (ref n) = n
val _ = p (Int.toString (r (ref 5)))
fun s (x as (a, b), 0) = x | s (_, n) = (n, n)
val _ = p (case s ((1, 2), 0) of (a, b) => \"(\" ^ Int.toString a ^ \",\" ^ Int.toString b ^ \")\")
val _ = p ((case SOME 3 of NONE => \"none\") handle Match => \"Match\")
val _ = p ((let val [x] = [1, 2] in \"one\" end) handle Bind => \"Bind\")
val _ = p (((fn (\"a\", #\"b\") => 1) (\"a\", #\"c\") ; \"no\") handle Match => \"Match\")"))))

(test decision-trees-local-and-functor-constructors
  (is (string= "a b c d "
               (run-sml-with-and-without-trees
                "fun p s = print (s ^ \" \")
fun f n = let datatype t = A | B of int | C of int * int
              fun g A = \"a\" | g (B 0) = \"b\" | g (B _) = \"x\" | g (C (_, 1)) = \"c\" | g _ = \"y\"
          in g (case n of 0 => A | 1 => B 0 | _ => C (1, 1)) end
val _ = p (f 0)  val _ = p (f 1)  val _ = p (f 2)
functor M (type u) = struct datatype t = X | Y of u * u fun h (Y (_, _)) = \"d\" | h X = \"e\" end
structure N = M (type u = int)
val _ = p (N.h (N.Y (1, 2)))"))))

(test decision-trees-switch-on-self-tail-call-arguments
  ;; The switches test the loop variables of the self-tail calls directly.
  (is (string= "41 3 "
               (run-sml-with-and-without-trees
                "fun p s = print (s ^ \" \")
fun count (0, a) = a | count (1, a) = count (0, a + 1) | count (n, a) = count (n - 1, a + 2)
val _ = p (Int.toString (count (21, 0)))
datatype d = X | Y | Z
fun walk (X, n) = n | walk (Y, n) = walk (X, n + 1) | walk (Z, n) = walk (Y, n + 2)
val _ = p (Int.toString (walk (Z, 0)))"))))

;;; Optimisations whose semantics must not show (docs/ROADMAP.md,
;;; "Measured 2026-11-03"): arrays of reals unboxed, Math opened, raising
;;; by THROW, equality open-coded, integer division inline.

(test real-arrays-keep-ieee-values-and-bounds
  (is (string= (lines "9.0 Subscript 4 true true true 18.0 ~0.0 nan true")
               (run-sml "val r = Array.tabulate (4, fn i => real i / 2.0)
val () = Array.update (r, 3, ~0.0)
val () = Array.copy {src = Array.fromList [9.0, 8.0], dst = r, di = 0}
fun sub (a, i) = Array.sub (a, i)
val x = sub (r, 1) + Vector.sub (Array.vector r, 2)
val e = (Array.sub (r, 4); \"none\") handle Subscript => \"Subscript\"
val n = Array.length (Array.fromList ([] : real list)) + Array.length (Array.array (0, 1.0))
        + Array.length r
val eq = r = r andalso not (Array.array (1, 0.0) = Array.array (1, 0.0))
val nan = Array.array (1, 0.0 / 0.0)
val _ = print (String.concatWith \" \" [Real.toString x, e, Int.toString n, Bool.toString eq,
  Bool.toString (Real.signBit (Array.sub (r, 3))), Bool.toString (Real.isNan (Array.sub (nan, 0))),
  Real.toString (Array.foldl (op +) 0.0 r), Real.toString (Math.sqrt ~0.0),
  Real.toString (Math.sqrt ~1.0), Bool.toString (Real.== (Math.exp 1000.0, Real.posInf))] ^ \"\\n\")"))))

(test arrays-are-equal-only-to-themselves
  (is (string= (lines "true false false true Subscript Size")
               (run-sml "val a = Array.array (2, 0)
fun same (x, y) = x = y
val _ = print (String.concatWith \" \" [Bool.toString (same (a, a)),
  Bool.toString (same (a, Array.array (2, 0))), Bool.toString ((a, 1) = (Array.array (2, 0), 1)),
  Bool.toString ([a] = [a]), (Array.update (a, 2, 1); \"none\") handle Subscript => \"Subscript\",
  (ignore (Array.array (~1, 0)); \"none\") handle Size => \"Size\"] ^ \"\\n\")"))))

(test exceptions-raised-through-handlers-and-lisp
  (is (string= (lines "10 7 9 101 1 caught")
               (run-sml "exception E of int
fun f 0 = raise E 0 | f n = (f (n - 1) handle E k => raise E (k + 1))
val a = f 10 handle E k => k
val b = (1 div 0) handle Div => 7
val c = (case 3 of 4 => 0) handle Match => 9
val d = ((raise E 1) handle Fail _ => 0) handle E k => k + 100
val h = let val r = ref 0 in ((r := 1; raise E 5) handle E _ => !r) end
val _ = print (String.concatWith \" \" (map Int.toString [a, b, c, d, h]) ^ \" \")
val _ = print (((List.app (fn x => if x > 1 then raise E x else ()) [1, 2]; \"none\")
                handle E 2 => \"caught\") ^ \"\\n\")")))
  (signals cl-sml::sml-raised-exception (run-sml "exception E val _ = (raise E) handle Div => ()")))

(test polymorphic-equality-specialised-at-known-types
  (is (string= (lines "true false true false true true true true")
               (run-sml "fun equal a b = (a = b)
fun neq a b = (a <> b)
fun member x a = List.exists (equal a) x
datatype c = R | G
val _ = print (String.concatWith \" \" (map Bool.toString
  [member [(1, 2), (3, 4)] (3, 4), member [(1, 2)] (2, 1), equal (\"a\", R) (\"a\", R),
   equal (\"a\", R) (\"a\", G), neq (1, \"x\") (1, \"y\"), equal () (),
   equal {a = 1, b = #\"c\"} {a = 1, b = #\"c\"}, equal ((1, 2), \"s\") ((1, 2), \"s\")]) ^ \"\\n\")"))))

(test inline-integer-division-keeps-div-and-overflow
  (is (string= (lines "~4 2 ~3 ~1 Div Div Overflow Overflow")
               (run-sml "fun t f = (Int.toString (f ()) handle Div => \"Div\" | Overflow => \"Overflow\")
val m = valOf Int.minInt
fun d (a, b) = a div b
val _ = print (String.concatWith \" \" [t (fn () => d (~7, 2)), t (fn () => ~7 mod 3),
  t (fn () => Int.quot (~7, 2)), t (fn () => Int.rem (~7, 2)), t (fn () => d (1, 0)),
  t (fn () => 1 mod 0), t (fn () => d (m, ~1)), t (fn () => Int.quot (m, ~1))] ^ \"\\n\")"))))

;;; Type declarations (docs/IR.md, "Declarations"): what the compiler
;;; declares of typed values must hold at the edges of their
;;; representations, whatever the policy.  :CHECKED checks every
;;; declaration, :FAST trusts them; neither, nor turning the declarations
;;; off, may change what the program prints.

(defparameter *representation-edges*
  "fun say s = print (s ^ \"\\n\")
fun t f = say (f () handle Overflow => \"Overflow\" | Div => \"Div\"
                         | Subscript => \"Subscript\" | Chr => \"Chr\")
val mx = valOf Int.maxInt
val mn = valOf Int.minInt
fun add (a : int, b : int) = a + b
fun neg (a : int) = ~a
fun twice (f : int -> int) (p : int * int) = f (#1 p) + f (#2 p)
val _ = t (fn () => Int.toString (add (mx, 1)))
val _ = t (fn () => Int.toString (add (mn, ~1)))
val _ = t (fn () => Int.toString (neg mn))
val _ = t (fn () => Int.toString (add (mx, 0) + add (mn, 0)))
val _ = t (fn () => Int.toString (twice (fn x => x) (mx, 1)))
val _ = t (fn () => Int.toString (twice (fn x => x div 0) (1, 1)))
fun addW (a : word, b : word) = a + b
fun addW8 (a : Word8.word, b : Word8.word) = a + b
val _ = t (fn () => Word.toString (addW (0wx3FFFFFFFFFFFFFFF, 0w1)))
val _ = t (fn () => Word.toString (addW (0w0 - 0w1, 0w0)))
val _ = t (fn () => Word8.toString (addW8 (0wxFF, 0w1)))
val _ = t (fn () => Word.toString (addW (valOf (Word.fromString \"3FFFFFFFFFFFFFFF\"), 0w0)))
fun divR (a : real, b : real) = a / b
fun selfDiv (x : real) = x / x
fun negR (x : real) = ~x
val nan = divR (0.0, 0.0)
val _ = say (String.concatWith \" \" (map Bool.toString
  [Real.== (nan, nan), nan < nan, Real.isNan nan, Real.== (selfDiv 0.0, 1.0), selfDiv 0.0 < 2.0,
   Real.signBit (negR 0.0), Real.== (negR 0.0, 0.0), divR (1.0, negR 0.0) < 0.0]))
val _ = say (Real.toString (divR (1.0, 0.0)) ^ \" \" ^ Real.toString (negR 0.0))
fun len (s : string) = size s
fun first (s : string) = String.sub (s, 0)
val _ = say (String.concatWith \" \" (map (Int.toString o len)
  [\"\", String.extract (\"abc\", 1, NONE), Substring.string (Substring.full \"abcd\"),
   implode [], CharVector.tabulate (3, fn _ => #\"x\"), String.map Char.toUpper \"ab\",
   Int.toString mn, Real.toString nan, \"a\" ^ \"\", concat [], str #\"z\"]))
val _ = t (fn () => str (first \"\"))
fun nextC (c : char) = chr (ord c + 1)
val _ = t (fn () => str (nextC #\"a\"))
val _ = t (fn () => str (nextC (chr 255)))
fun sumA (a : real array) = Array.foldl op+ 0.0 a
fun sizeA (a : int array) = Array.length a
val _ = say (Real.toString (sumA (Array.fromList [1.0, 2.5])) ^ \" \" ^
             Real.toString (sumA (Array.array (0, 0.0))) ^ \" \" ^
             Int.toString (sizeA (Array.fromList [])))
fun useF (f : string -> exn) = case f \"x\" of Fail s => s | _ => \"?\"
fun useC (f : int -> int option) = valOf (f 3)
fun recF ({a, b} : {a : int, b : string}) = a + size b
fun lst (xs : int list, ys : int list) = length (xs @ ys)
val _ = say (useF Fail ^ \" \" ^ Int.toString (useC SOME) ^ \" \" ^
             Int.toString (recF {a = 1, b = \"xy\"}) ^ \" \" ^ Int.toString (lst ([], [1])))
functor F (X : sig datatype t = A of int val get : t -> int end) =
struct fun g (f : int -> X.t) = X.get (f 7) val v = g X.A end
structure S = F (struct datatype t = A of int fun get (A n) = n end)
val _ = say (Int.toString S.v)"
  "Values at the edges of their representations, through functions whose
parameters are declared.")

(defparameter *representation-edge-results*
  (list "Overflow" "Overflow" "Overflow" "~1" "Overflow" "Div"
        "0" "3FFFFFFFFFFFFFFF" "0" "3FFFFFFFFFFFFFFF"
        "false false true false false true true true"
        "inf ~0.0"
        "0 2 4 0 3 2 20 3 1 0 1"
        "Subscript" "b" "Chr"
        "3.5 0.0 0"
        "x 3 3 1"
        "7"))

(test type-declarations-hold-at-representation-edges
  (dolist (setting '((:default t) (:default nil) (:checked t) (:debug t) (:fast t)))
    (destructuring-bind (policy declarations) setting
      (let ((cl-sml:*sml-optimize-policy* policy)
            (cl-sml:*sml-type-declarations* declarations))
        (is (string= (apply #'lines *representation-edge-results*)
                     (run-sml *representation-edges*))
            "Policy ~S, declarations ~S" policy declarations)))))

(test loop-records-flattened-keep-closures-apart
  ;; A loop's record parameter becomes one variable per field
  ;; (IR-FLATTEN-LOOP-RECORDS); a closure over a field still sees the
  ;; value of its own iteration.
  (is (string= "4 2 1 | 13"
               (run-sml "fun loop 0 p acc = (p, acc)
                           | loop n {x, y} acc = loop (n - 1) {x = y, y = x + n} ((fn () => x) :: acc)
                         val ({x, y}, fs) = loop 3 {x = 1, y = 2} []
                         fun sum 0 (a, b) = a + b
                           | sum n (a, b) = sum (n - 1) (b, a + 1)
                         val _ = print (String.concatWith \" \" (map (fn f => Int.toString (f ())) fs)
                                        ^ \" | \" ^ Int.toString (sum 5 (x, y) - 1))"))))

;;; The Basis's containers, compiled with the checker's types
;;; (*SML-TYPED-BASIS-FILES* in src/basis.lisp).

(test array2-and-arrays-at-real
  (is (string= (lines "21.0 4 Subscript Subscript Subscript 2x3 9.0 true 5.0 1.5")
               (run-sml "val a = Array2.tabulate Array2.RowMajor (2, 3, fn (i, j) => real (i * 3 + j))
fun t f = (Real.toString (f ()) handle Subscript => \"Subscript\")
val _ = Array2.update (a, 1, 2, 11.0)
val s = Array2.fold Array2.RowMajor (fn (x, y) => x + y) 0.0 a
val ints = Array2.tabulate Array2.ColMajor (3, 3, fn (i, j) => i + j)
val (r, c) = Array2.dimensions a
fun last arr = Array.sub (arr, Array.length arr - 1)
val v = Array.tabulate (4, fn i => real i)
val _ = Array.modify (fn x => x + 1.0) v
val poly = (last v, last (Array.fromList [1, 2, 5]))
val _ = print (String.concatWith \" \" [Real.toString s,
  Int.toString (Array2.sub (ints, 2, 2)), t (fn () => Array2.sub (a, 2, 0)),
  t (fn () => Array2.sub (a, 0, 3)), t (fn () => Array2.sub (a, ~1, 0)),
  Int.toString r ^ \"x\" ^ Int.toString c,
  Real.toString (Array.foldl (op +) ~1.0 v), Bool.toString (Array.exists (fn x => x > 3.5) v),
  Real.toString (real (#2 poly)), Real.toString (#1 poly - 2.5)] ^ \"\\n\")"))))

(test list-functions-keep-order-and-take-long-lists
  (is (string= (lines "abcdABxyz [2,4] [1,3] [1,2,3,4,5] 1-(2-(3-0)) Subscript 200000 200001 UnequalLengths [11,22]")
               (run-sml "fun say s x = (print s; x)
fun show l = \"[\" ^ String.concatWith \",\" (map Int.toString l) ^ \"]\"
val _ = List.map (fn s => say s ()) [\"a\", \"b\"]
val _ = List.filter (fn s => say s true) [\"c\", \"d\"]
val _ = List.mapPartial (fn s => say s NONE : int option) [\"A\", \"B\"]
val _ = List.partition (fn s => say s false) [\"x\", \"y\", \"z\"]
val (e, d) = List.partition (fn x => x mod 2 = 0) [1, 2, 3, 4]
val big = List.tabulate (200000, fn i => i)
val _ = print (\" \" ^ String.concatWith \" \" [show e, show d, show (List.concat [[1], [], [2, 3], [4, 5]]),
  List.foldr (fn (x, s) => if s = \"\" then Int.toString x ^ \"-0\"
                           else Int.toString x ^ \"-(\" ^ s ^ \")\") \"\" [1, 2, 3],
  (show (List.take ([1, 2], 3)) handle Subscript => \"Subscript\"),
  Int.toString (List.foldr (fn (_, n) => n + 1) 0 (List.map (fn x => x + 1) big)),
  Int.toString (length (List.@ (big, [1]))),
  (show (ListPair.mapEq (op +) ([1], [])) handle ListPair.UnequalLengths => \"UnequalLengths\"),
  show (ListPair.map (op +) ([1, 2, 3], [10, 20]))] ^ \"\\n\")"))))

(test string-building-functions
  (is (string= (lines "abcd  a,b,c x  bc Subscript Subscript Subscript [] 80000 aXc Subscript 9 Subscript")
               (run-sml "fun t f = (f () handle Subscript => \"Subscript\")
val mx = valOf Int.maxInt
val v = Vector.fromList [1, 2, 3]
val _ = print (String.concatWith \" \" [String.concat [\"ab\", \"\", \"cd\"], String.concat [],
  String.concatWith \",\" [\"a\", \"b\", \"c\"], String.concatWith \",\" [\"x\"], String.concatWith \",\" [],
  String.substring (\"abcd\", 1, 2), t (fn () => String.substring (\"abc\", 1, mx)),
  t (fn () => String.substring (\"abc\", ~1, 1)), t (fn () => substring (\"abc\", 2, 2)),
  \"[\" ^ String.substring (\"abc\", 3, 0) ^ \"]\",
  Int.toString (size (String.translate (fn c => str c ^ \"!\")
                        (implode (List.tabulate (40000, fn _ => #\"a\"))))),
  CharVector.update (\"abc\", 1, #\"X\"), t (fn () => CharVector.update (\"abc\", 3, #\"X\")),
  Int.toString (Vector.sub (Vector.update (v, 1, 9), 1)),
  t (fn () => Int.toString (Vector.length (Vector.update (v, 3, 0))))] ^ \"\\n\")"))))

(test real-and-word-conversions-inline
  ;; Real.fromInt, Real.floor and the like and the word structures' + - *
  ;; are opened by the compiler; at the edges they agree with the run time.
  (is (string= (lines "3.0 ~4 ~3 ~3 ~4 2 2 1000000000000000000 Overflow Overflow Domain 4.61168601843E18 FFFFFFFF 1 FE 3FFFFFFFFFFFFFFF false false true")
               (run-sml "fun t f = (Int.toString (f ()) handle Overflow => \"Overflow\" | Domain => \"Domain\")
fun id x = x
val x = id ~3.5
val nan = id (0.0 / 0.0)
val _ = print (String.concatWith \" \" [Real.toString (real (id 3)),
  t (fn () => floor x), t (fn () => ceil x), t (fn () => trunc x), t (fn () => round x),
  t (fn () => round (id 2.5)), t (fn () => round (id 1.5)),
  t (fn () => floor (id 1E18)), t (fn () => floor (id 1E19)), t (fn () => trunc (id (1.0 / 0.0))),
  t (fn () => round nan), Real.toString (Real.fromInt (id (valOf Int.maxInt))),
  Word32.toString (Word32.- (id 0w0, 0w1)), Word32.toString (Word32.* (id 0wxFFFFFFFF, 0wxFFFFFFFF)),
  Word8.toString (Word8.+ (id 0wxFF, 0wxFF)), Word.toString (Word.- (id 0w0, 0w1)),
  Bool.toString (nan > 1.0), Bool.toString (id 1.0 < nan), Bool.toString (id 1.0 < id (1.0 / 0.0))] ^ \"\\n\")"))))

(test basis-edge-cases
  ;; Values the Basis Library prescribes at the edges.
  (is (string= (lines "Subscript 2 abc NONE true NONE SOME: NONE 1.0 2.0 Domain")
               (run-sml "fun t f = (f () handle Subscript => \"Subscript\" | Domain => \"Domain\")
val nan = 0.0 / 0.0
fun opt f NONE = \"NONE\" | opt f (SOME x) = f x
val _ = print (String.concatWith \" \" [
  t (fn () => Substring.string (Substring.slice (Substring.full \"abc\", ~1, NONE))),
  Int.toString (Substring.size (#1 (Substring.position \"cd\" (Substring.full \"abcd\")))),
  Substring.string (#1 (Substring.position \"x\" (Substring.full \"abc\"))),
  opt Bool.toString (Bool.fromString \"\\001true\"), opt Bool.toString (Bool.fromString \" \\ttrue\"),
  opt (fn s => s) (String.fromString \"\\\\q\"), opt (fn s => \"SOME:\" ^ s) (String.fromString \"\"),
  opt (fn s => s) (String.fromString \"\\\\ a\"),
  Real.toString (Real.min (nan, 1.0)), Real.toString (Real.max (2.0, nan)),
  t (fn () => Int.toString (Real.sign nan))] ^ \"\\n\")"))))

(test math-edge-cases
  (is (string= (lines "1.0 ~8.0 nan nan ~inf ~0.0 inf nan"
                      "~inf ~inf nan true true"
                      "nan 2.0 nan 1.0 ~1.5"
                      "inf true true 0.0 0.1E~322 0.0"
                      "Overflow Div 1.0")
               (run-sml "fun id x = x
val inf = id 1.0 / 0.0  val nan = inf - inf
val r = Real.toString
fun line l = print (String.concatWith \" \" l ^ \"\\n\")
fun pow x y = r (Math.pow (x, y))
val _ = line [pow 0.0 0.0, pow ~2.0 3.0, pow ~2.0 0.5, pow 1.0 inf, pow ~0.0 ~3.0,
              pow (~inf) ~3.0, pow 0.0 ~2.5, pow nan 1.0]
val _ = line [r (Math.ln 0.0), r (Math.ln ~0.0), r (Math.log10 ~1.0),
              Bool.toString (Real.== (Math.log10 1000.0, 3.0)),
              Bool.toString (Real.== (Math.log10 1E~5, ~5.0))]
val _ = line [r (Real.rem (inf, 2.0)), r (Real.rem (2.0, inf)), r (Real.rem (2.0, 0.0)),
              r (Real.rem (1E300, 7.0)), r (Real.rem (~7.5, 2.0))]
val _ = line [r (Real.nextAfter (inf, 0.0)),
              Bool.toString (Real.== (Real.nextAfter (1.0, 0.0), 1.0 - Math.pow (2.0, ~53.0))),
              Bool.toString (Real.== (Real.nextAfter (1.0, 2.0), 1.0 + Math.pow (2.0, ~52.0))),
              r (Real.nextAfter (Real.minPos, 0.0)),
              Real.fmt StringCvt.EXACT (Real.nextAfter (Real.minPos, 1.0)),
              r (Real.nextAfter (0.0, 0.0))]
fun check x = r (Real.checkFloat x) handle Overflow => \"Overflow\" | Div => \"Div\"
val _ = line [check inf, check nan, check 1.0]"))))

(test closed-and-failing-streams
  (is (string= (lines "TextIO.output true TextIO.output1 ok ok" "one [] NONE true NONE"
                      "TextIO.openIn TextIO.openOut ok Size"
                      "BinIO.output1 255 0 true")
               (run-sml "fun io f = (f (); \"ok\") handle IO.Io {function, ...} => function | Size => \"Size\"
fun line l = print (String.concatWith \" \" l ^ \"\\n\")
val f = OS.FileSys.tmpName ()
val out = TextIO.openOut f
val _ = (TextIO.output (out, \"one\"); TextIO.closeOut out)
val closed = (TextIO.output (out, \"x\"); false)
             handle IO.Io {cause = IO.ClosedStream, ...} => true
val _ = line [io (fn () => TextIO.output (out, \"x\")), Bool.toString closed,
              io (fn () => TextIO.output1 (out, #\"x\")),
              io (fn () => TextIO.closeOut out), io (fn () => TextIO.flushOut out)]
val i = TextIO.openIn f
val s = TextIO.inputAll i
val _ = (TextIO.closeIn i; TextIO.closeIn i)
val _ = line [s, \"[\" ^ TextIO.inputAll i ^ \"]\", getOpt (TextIO.inputLine i, \"NONE\"),
              Bool.toString (TextIO.endOfStream i),
              case TextIO.input1 i of NONE => \"NONE\" | SOME _ => \"SOME\"]
val b = BinIO.openOut f
val _ = (BinIO.output1 (b, 0wxFF); BinIO.closeOut b)
val i = TextIO.openIn f
val _ = line [io (fn () => ignore (TextIO.openIn \"/nonexistent/x\")),
              io (fn () => ignore (TextIO.openOut \"/nonexistent/x\")),
              io (fn () => ignore (TextIO.inputAll i)),
              io (fn () => ignore (TextIO.inputN (i, ~1)))]
val _ = TextIO.closeIn i
val i = BinIO.openIn f
val byte = Word8.toInt (valOf (BinIO.lookahead i))
val _ = BinIO.closeIn i
val _ = line [io (fn () => BinIO.output1 (b, 0w1)), Int.toString byte,
              Int.toString (Word8Vector.length (BinIO.inputAll i)),
              Bool.toString (BinIO.endOfStream i)]
val _ = OS.FileSys.remove f"))))

(test file-system-errors-and-names
  (is (string= (lines "SysErr SysErr SysErr SysErr SysErr SysErr ok SysErr"
                      "a[1].txt,b*,c.d,sub[1]" "true sub[1] false false")
               (run-sml "fun t f = (f (); \"ok\") handle OS.SysErr _ => \"SysErr\"
fun line l = print (String.concatWith \" \" l ^ \"\\n\")
structure F = OS.FileSys
val d = F.tmpName ()
val _ = (F.remove d; F.mkDir d)
fun at n = OS.Path.joinDirFile {dir = d, file = n}
val _ = line [t (fn () => F.mkDir d), t (fn () => F.mkDir (d ^ \"/x/y\")), t (fn () => F.rmDir (at \"x\")),
              t (fn () => F.chDir (at \"x\")), t (fn () => ignore (F.isDir (at \"x\"))),
              t (fn () => ignore (F.openDir (at \"x\"))), t (fn () => F.setTime (d, NONE)),
              t (fn () => F.remove (at \"x\"))]
(* names that mean something else in a Lisp pathname *)
val files = [\"a[1].txt\", \"b*\", \"c.d\"]
val _ = app (fn n => TextIO.closeOut (TextIO.openOut (at n))) files
val _ = F.mkDir (at \"sub[1]\")
fun entries s = case F.readDir s of NONE => [] | SOME n => n :: entries s
fun insert (x, []) = [x] | insert (x : string, y :: ys) = if x < y then x :: y :: ys else y :: insert (x, ys)
val _ = line [String.concatWith \",\" (foldl insert [] (entries (F.openDir d)))]
val old = F.getDir ()
val _ = F.chDir (at \"sub[1]\")
val here = OS.Path.file (F.getDir ())
val _ = F.chDir old
val _ = line [Bool.toString (F.fullPath (at \"b*\") = F.fullPath d ^ \"/b*\"), here,
              Bool.toString (F.isLink (at \"sub[1]\")), Bool.toString (F.isLink (at \"a[1].txt\"))]
val _ = (app (F.remove o at) files; F.rmDir (at \"sub[1]\"); F.rmDir d)"))))


(test equality-at-datatypes
  ;; Equality at a known type is compiled for the type; at a type variable
  ;; it is SML-EQUAL.  Compare the two on all pairs of values.
  (is (string= (lines "exp 12 true" "tree 5 true" "nest 4 true" "mutual 5 true" "fields 7 true"
                      "refs 4 true" "list 6 true" "option 4 true" "opaque 3 true" "functor 3 true"
                      "local 4 true" "copy 3 true" "redeclared 4 true" "myoption 3 true"
                      "constants true false true true false")
               (run-sml "val unknown = ref 0
fun poly (x : ''a, y : ''a) = (unknown := !unknown + 1; if !unknown < 0 then false else x = y)
fun check name typed vs =
  let val pairs = List.concat (map (fn x => map (fn y => (x, y)) vs) vs)
      val same = length (List.filter typed pairs)
  in print (name ^ \" \" ^ Int.toString same ^ \" \"
            ^ Bool.toString (List.all (fn p => typed p = poly p) pairs) ^ \"\\n\") end

datatype exp = Var of string | Num of int | Big of IntInf.int | Add of exp * exp | Neg of exp
             | At of {line : int, name : string} | U of unit | Hole
fun sum n = if n = 0 then Num 0 else Add (sum (n - 1), Num n)
val _ = check \"exp\" (fn (a : exp, b) => a = b)
  [Var \"a\", Var (str #\"a\"), Num 1, Big (IntInf.pow (2, 70)), Neg (Num 1), sum 3, sum 4,
   At {line = 1, name = \"x\"}, U (), Hole]
datatype ('b, 'a) tree = Leaf | Node of ('b, 'a) tree * 'a * 'b * ('b, 'a) tree
fun t (n, s) = if n = 0 then Leaf else Node (t (n - 1, s), n, s, Leaf)
val _ = check \"tree\" (fn (a : (string, int) tree, b) => a = b)
  [Leaf, t (3, \"x\"), t (3, \"y\"), t (4, \"x\"), Node (Leaf, 1, \"x\", t (1, \"x\"))]
(* not regular: each level is another instance *)
datatype 'a nest = Nil | Cons of 'a * ('a * 'a) nest
fun deep (n, x : int) = Cons (x, if n = 0 then Nil else
  Cons ((x, x), Cons (((x, x), (x, n)), Nil)))
val _ = check \"nest\" (fn (a : int nest, b) => a = b) [Nil, deep (0, 1), deep (1, 1), deep (2, 1)]
datatype even = Z | E of odd and odd = O of even
val _ = check \"mutual\" (fn (a : even, b) => a = b) [Z, E (O Z), E (O (E (O Z))), E (O (E (O (E (O Z)))))
  , E (O (E (O (E (O (E (O Z)))))))]
datatype f = F of int vector * char list | G of (int * string option) list | H of bool * word * f option
val _ = check \"fields\" (fn (a : f * int, b) => a = b)
  [(F (Vector.fromList [1, 2], [#\"a\"]), 1), (F (Vector.fromList [1, 2], [#\"b\"]), 1), (G [], 1),
   (G [(1, SOME \"x\")], 1), (G [(1, NONE)], 1), (H (true, 0w1, NONE), 1), (H (true, 0w1, SOME (G [])), 1)]
datatype r = R of int ref * int array
val r1 = ref 1 val r2 = ref 1 val a1 = Array.fromList [1] val a2 = Array.fromList [1]
val _ = check \"refs\" (fn (a : r, b) => a = b) [R (r1, a1), R (r2, a1), R (r1, a2), R (r2, a2)]
val _ = check \"list\" (fn (a : (int * string) list, b) => a = b)
  [[], [(1, \"a\")], [(1, \"b\")], [(1, \"a\"), (2, \"b\")], [(2, \"b\")], [(1, \"a\"), (2, \"b\"), (3, \"\")]]
val _ = check \"option\" (fn (a : int option option, b) => a = b) [NONE, SOME NONE, SOME (SOME 1), SOME (SOME 2)]
structure S :> sig eqtype t val a : t val b : t val c : t datatype u = X of t | Y end =
  struct datatype t = A of int | B of t * t val a = A 1 val b = B (a, a) val c = B (a, b)
         datatype u = X of t | Y end
val _ = check \"opaque\" (fn (a : S.u, b) => a = b) [S.X S.a, S.X S.b, S.Y]
functor M (eqtype t val x : t) = struct datatype d = P of t * int | Q of d | N end
structure M1 = M (type t = string val x = \"\")
val _ = check \"functor\" (fn (a : M1.d, b) => a = b) [M1.P (\"a\", 1), M1.Q (M1.P (\"a\", 1)), M1.N]
val _ = let datatype l = A of int * int | B of string | C
        in check \"local\" (fn (a : l, b) => a = b) [A (1, 2), A (2, 1), B \"x\", C] end
datatype copy = datatype exp
val _ = check \"copy\" (fn (a : copy, b) => a = b) [Num 1, Hole, Add (Num 1, Hole)]
val old = Num 1
datatype num = Num of int * int | Add of num
val _ = check \"redeclared\" (fn ((a, x : exp), (b, y)) => a = b andalso x = y)
  [(Num (1, 2), old), (Num (2, 1), old), (Add (Num (1, 2)), old), (Num (1, 2), Hole)]
datatype 'a option = NONE | SOME of 'a * 'a
val _ = check \"myoption\" (fn (a : int option, b) => a = b) [NONE, SOME (1, 2), SOME (2, 1)]
fun id x = x
val _ = print (String.concatWith \" \" (\"constants\" :: map Bool.toString
  [id Hole = Hole, id (Neg Hole) = Hole, id [1] <> [], [] = tl [1], NONE = id (SOME (1, 1))]) ^ \"\\n\")"))))

(test functions-that-return-a-local-function
  ;; `fun f x = let fun g y = e in g end' is inlined like `fun f x y = e';
  ;; as a value, or applied to one argument, it is still what it was.
  (is (string= (lines "x32.0 32.0 32.0 32.0 6.0" "5.0,7.0,9.0 5.0,7.0,9.0 12.0,15.0,18.0"
                      "2.0,4.0,6.0 11 11 12 [1][1][2]ab ba 120 7")
               (run-sml "type vec = real * real * real
fun dot ((x1, y1, z1) : vec) = let fun d (x2, y2, z2) = x1 * x2 + y1 * y2 + z1 * z2 in d end
fun add ((x1, y1, z1) : vec) = let fun a (x2, y2, z2) = (x1 + x2, y1 + y2, z1 + z2) in a end
fun scale ((x, y, z) : vec) = let fun s a = (a * x, a * y, a * z) in s end
val a = (1.0, 2.0, 3.0) val b = (4.0, 5.0, 6.0)
fun known (m : vec, d : vec) = dot m d
val da = dot a
fun apply f x = f x
val r = Real.toString
fun show (x, y, z) = String.concatWith \",\" [r x, r y, r z]
val _ = print (\"x\" ^ String.concatWith \" \"
  [r (known (a, b)), r (da b), r (apply (dot a) b), r (apply (apply dot a) b),
   r (hd (map da [(1.0, 1.0, 1.0)]))] ^ \"\\n\")
fun sum (f, vs) = let fun g (u, v) = add u v in foldl g f vs end
val _ = print (String.concatWith \" \" [show (add a b), show (apply (add a) b), show (sum (a, [b, (7.0, 8.0, 9.0)]))] ^ \"\\n\")
val log = ref \"\"
fun note s = log := !log ^ s
fun once n = let fun k m = (note (\"[\" ^ Int.toString m ^ \"]\"); n + m) in k end
fun pair (s, t) = let fun p () = s ^ t in p end
fun swap (s, t) = let fun p (x, y) = t ^ s ^ x ^ y in p end
fun fact n = let fun go (0, acc) = acc | go (i, acc) = go (i - 1, acc * i) in go end (n, 1)
fun first (n, _) = let fun f (a, b) = n + a + b in f end
val k = once 10
val _ = print (String.concatWith \" \" [show (scale a 2.0), Int.toString (k 1), Int.toString (once 10 1),
  Int.toString (first (5, \"\") (3, 4)), !log ^ \"[2]\" ^ pair (\"a\", \"b\") (), swap (\"a\", \"b\") (\"\", \"\"),
  Int.toString (fact 5), Int.toString (foldl (fn (x, y) => first (x, ()) (y, 0)) 0 [3, 4])] ^ \"\\n\")"))))

(test loop-records-passed-on
  ;; A loop's tuple that a tail call passes on unchanged keeps its fields.
  (is (string= (lines "2 3 4 | 2 3 4" "1,3 | 1,3 | a,bc" "10 23")
               (run-sml "structure V = VectorSlice structure A = ArraySlice
val i2s = Int.toString
val v = V.full (Vector.fromList [1, 2, 3, 4]) val a = A.full (Array.fromList [1, 2, 3, 4])
fun show f s = String.concatWith \" \" (rev (f (fn (x, l) => i2s x :: l) [] s))
val _ = print (show V.foldl (V.subslice (v, 1, NONE)) ^ \" | \" ^ show A.foldl (A.subslice (a, 1, NONE)) ^ \"\\n\")
fun item length NONE = \"NONE\" | item length (SOME (x, rest)) = i2s x ^ \",\" ^ i2s (length rest)
val _ = print (item V.length (V.getItem v) ^ \" | \" ^ item A.length (A.getItem a) ^ \" | \"
  ^ (case CharVectorSlice.getItem (CharVectorSlice.full \"abc\") of
       SOME (c, r) => str c ^ \",\" ^ CharVectorSlice.vector r | NONE => \"NONE\") ^ \"\\n\")
fun clip (r as (lo, hi), n, NONE) = clip (r, n, SOME (hi - lo))
  | clip (r as (lo, hi), n, SOME m) = if m > 5 then clip ((lo + 1, hi), n + 1, SOME (m - 1)) else lo + hi + n
fun get (p : int * int, 0, acc) = acc + #1 p | get (p, n, acc) = get (p, n - 1, acc + #2 p)
val _ = print (i2s (clip ((1, 7), 0, NONE)) ^ \" \" ^ i2s (get ((3, 5), 4, 0)) ^ \"\\n\")"))))

(test functional-streams
  ;; StreamIO, and the operations that connect it with TextIO and BinIO.
  (is (string= (lines "functional [on] [e\\ntwo] [e\\ntwo] []   o"
                      "imperative [one] false"
                      "line [one\\n][two 42 x\\n]"
                      "all [ 42 x\\nlast] true NONE [] NONE"
                      "set [ 42 x\\n] [last\\n] true"
                      "scan [e\\ntwo ] 42 [ x\\nlast]"
                      "scanfail true [one] 5"
                      "closed [] [one\\ntwo 42 x\\nlast]"
                      "mk [e] [\\n] [e]"
                      "string [a\\nb] [a\\nb] 3"
                      "partly [ne] [ne] Size"
                      "fclosed [ne\\ntwo 42 x\\nlast]"
                      "mode LINE NO"
                      "out TextIO.output"
                      "file [abcdey99!printed]"
                      "pos StreamIO.getPosOut"
                      "bytes 9000 27 1001 10001 0 true"
                      "lines 3000 4498500 13890")
               (run-sml "structure T = TextIO structure S = TextIO.StreamIO structure F = OS.FileSys
fun line l = print (String.concatWith \" \" l ^ \"\\n\");
val i2s = Int.toString val b2s = Bool.toString;
val f = F.tmpName ();
fun write s = let val out = T.openOut f in T.output (out, s); T.closeOut out end;
fun q s = \"[\" ^ String.toString s ^ \"]\";
fun o1 NONE = \"NONE\" | o1 (SOME (c, _)) = str c;
val _ = write \"one\\ntwo 42 x\\nlast\";
val i = T.openIn f;
val s0 = T.getInstream i;
val (a, s1) = S.inputN (s0, 2);
val (b, s2) = S.inputN (s1, 5);
val (b', _) = S.inputN (s1, 5);
val _ = line [\"functional\", q a, q b, q b', q (#1 (S.inputN (s0, 0))), o1 (S.input1 s2), o1 (S.input1 s0)];
val _ = line [\"imperative\", q (T.inputN (i, 3)), b2s (T.endOfStream i)];
val _ = line [\"line\", case S.inputLine s0 of SOME (l, s) => q l ^ q (valOf (Option.map #1 (S.inputLine s))) | NONE => \"NONE\"];
val (all, e) = S.inputAll s2;
val _ = line [\"all\", q all, b2s (S.endOfStream e), o1 (S.input1 e), q (#1 (S.input e)), case S.inputLine e of NONE => \"NONE\" | _ => \"SOME\"];
val _ = T.setInstream (i, s2);
val _ = line [\"set\", q (valOf (T.inputLine i)), q (valOf (T.inputLine i)), b2s (T.inputLine i = NONE)];
val _ = T.setInstream (i, s1);
val _ = line [\"scan\", (case T.inputN (i, 6) of s => q s), i2s (valOf (T.scanStream (Int.scan StringCvt.DEC) i)), q (T.input i)];
val _ = T.setInstream (i, s0);
val _ = line [\"scanfail\", b2s (T.scanStream (Int.scan StringCvt.DEC) i = NONE), q (T.inputN (i, 3)), case T.canInput (i, 5) of SOME n => i2s n | NONE => \"NONE\"];
val _ = T.closeIn i;
val _ = line [\"closed\", q (T.inputAll i), q (#1 (S.inputAll s0))];
val m = T.mkInstream s1; val m2 = T.mkInstream s1;
val _ = line [\"mk\", q (T.inputN (m, 1)), q (T.inputN (m, 1)), q (T.inputN (m2, 1))];
val st = T.openString \"a\\nb\"; val ss = T.getInstream st;
val _ = line [\"string\", q (T.inputAll st), q (#1 (S.inputAll ss)), case S.canInput (ss, 10) of SOME n => i2s n | _ => \"NONE\"];
(* a stream read partly before getInstream *)
val i = T.openIn f; val _ = T.input1 i; val g = T.getInstream i;
val _ = line [\"partly\", q (#1 (S.inputN (g, 2))), q (T.inputN (i, 2)), (S.inputN (g, ~1); \"?\") handle Size => \"Size\"];
val _ = S.closeIn g; val _ = line [\"fclosed\", q (#1 (S.inputAll g))];
(* output *)
val out = T.openOut f; val fo = T.getOutstream out;
val _ = (T.output (out, \"ab\"); S.output (fo, \"cd\"); S.output1 (fo, #\"e\"); S.outputSubstr (fo, Substring.substring (\"xyz\", 1, 1)));
val p = T.getPosOut out; val _ = T.output (out, \"12345\"); val _ = T.setPosOut (out, p); val _ = T.output (out, \"99\");
val _ = S.setBufferMode (fo, IO.LINE_BUF);
fun mode IO.NO_BUF = \"NO\" | mode IO.LINE_BUF = \"LINE\" | mode IO.BLOCK_BUF = \"BLOCK\";
val _ = line [\"mode\", mode (S.getBufferMode fo), mode (S.getBufferMode (T.getOutstream T.stdErr))];
val old = T.getOutstream T.stdOut;
val _ = T.setOutstream (T.stdOut, fo); val _ = print \"!printed\"; val _ = T.setOutstream (T.stdOut, old);
val _ = S.closeOut fo;
val _ = line [\"out\", (T.output (out, \"x\"); \"?\") handle IO.Io {function, cause = IO.ClosedStream, ...} => function];
val i = T.openIn f val _ = line [\"file\", q (T.inputAll i)] val _ = T.closeIn i;
val _ = line [\"pos\", (T.getPosOut (T.mkOutstream old); \"?\") handle IO.Io {cause = IO.RandomAccessNotSupported, function, ...} => function];
(* bytes *)
structure B = BinIO structure BS = BinIO.StreamIO;
val out = B.openOut f; val _ = B.output (out, Word8Vector.tabulate (10000, Word8.fromInt)); val _ = BS.output1 (B.getOutstream out, 0w7); val _ = B.closeOut out;
val i = B.openIn f; val _ = B.lookahead i; val s = B.getInstream i;
val (v, r) = BS.inputN (s, 9000);
val _ = line [\"bytes\", i2s (Word8Vector.length v), Word8.toString (Word8Vector.sub (v, 8999)), i2s (Word8Vector.length (#1 (BS.inputAll r))), i2s (Word8Vector.length (B.inputAll i)), Word8.toString (#1 (valOf (BS.input1 s))), b2s (B.endOfStream i)];
val _ = B.closeIn i;
(* more than one buffer of text *)
val _ = write (String.concat (List.tabulate (3000, fn i => i2s i ^ \"\\n\")));
val i = T.openIn f; val s = T.getInstream i;
fun lines (s, n, t) = case S.inputLine s of NONE => (n, t) | SOME (l, s) => lines (s, n + 1, t + valOf (Int.fromString l));
val (n, t) = lines (s, 0, 0); val _ = line [\"lines\", i2s n, i2s t, i2s (size (T.inputAll i))];
val _ = F.remove f;"))))

(test standard-streams-are-looked-up-at-each-use
  ;; After a program has taken stdOut's StreamIO stream, `print' still goes
  ;; to the Lisp stream that is standard output at the time.
  (run-sml "val saved = TextIO.getOutstream TextIO.stdOut")
  (is (string= (lines "a b") (run-sml "val _ = print \"a \"
val _ = TextIO.StreamIO.output (TextIO.getOutstream TextIO.stdOut, \"b\\n\")"))))

(test decimal-approximations
  (is (string= (lines "nan+/0 normal+123456/3 normal-1/1 normal+1/0 normal+5/~1 normal+1/24 subnormal+5/~323 normal+17976931348623157/309 zero+/0 zero-/0 inf+/0 inf-/0"
                      "nan 0.123456E3 ~0.1E1 0.1 0.5E~1 0.1E24 0.5E~323 0.17976931348623157E309 0.0 ~0.0 inf ~inf"
                      "true"
                      "true true true"
                      "1.25 ~0.5 ~0.0 NONE NONE inf ~0.0 inf 0.0 ~0.0 ~inf")
               (run-sml "val r = Real.toString  val b = Bool.toString  val i = Int.toString
fun line l = print (String.concatWith \" \" l ^ \"\\n\")
fun cls c = case c of IEEEReal.NAN => \"nan\" | IEEEReal.INF => \"inf\" | IEEEReal.ZERO => \"zero\"
                    | IEEEReal.NORMAL => \"normal\" | IEEEReal.SUBNORMAL => \"subnormal\"
fun show ({class, sign, digits, exp} : IEEEReal.decimal_approx) =
    String.concat [cls class, if sign then \"-\" else \"+\", String.concat (map i digits), \"/\", i exp]
val inf = Real.posInf  val nan = inf - inf
val xs = [123.456, ~1.0, 0.1, 0.05, 1E23, Real.minPos, Real.maxFinite, 0.0, ~0.0, inf, ~inf]
val _ = line (map (show o Real.toDecimal) (nan :: xs))
val _ = line (map (IEEEReal.toString o Real.toDecimal) (nan :: xs))
val _ = line [b (List.all (fn x => IEEEReal.toString (Real.toDecimal x) = Real.fmt StringCvt.EXACT x)
                          (nan :: xs))]
fun same x = let val y = valOf (Real.fromDecimal (Real.toDecimal x))
             in Real.== (x, y) andalso Real.signBit x = Real.signBit y end
fun many (0, _) = true
  | many (n, x) = same x andalso same (~x) andalso same (1.0 / x) andalso many (n - 1, x * 7.000737)
val _ = line [b (List.all same xs), b (many (700, 1E~300)),
              b (Real.isNan (valOf (Real.fromDecimal (Real.toDecimal nan))))]
fun from (class, sign, digits, exp) =
    case Real.fromDecimal {class = class, sign = sign, digits = digits, exp = exp} of
      NONE => \"NONE\" | SOME x => r x
val N = IEEEReal.NORMAL
val _ = line [from (N, false, [1,2,5], 1), from (N, true, [0,0,5], 2), from (N, true, [], 7),
              from (N, false, [1,10], 0), from (N, false, [~1], 0), from (N, false, [1], 400),
              from (N, true, [1], ~400), from (N, false, [1], valOf Int.maxInt),
              from (N, false, [0,1], valOf Int.minInt), from (IEEEReal.ZERO, true, [1], 1),
              from (IEEEReal.INF, true, [77], 0)]")))
  (is (string= (lines "normal+125/2<> normal-125/2<x> normal+5/0<> normal+5/1<.> normal+1/3<> zero+/0<> zero-/0<> normal+1/1<e> normal+15/1<e+z> normal+1/3<> normal+1/~1<> NONE NONE NONE NONE normal+1/~319<>"
                      "inf+/0<> inf-/0<> inf+/0<in> nan-/0<> nan+/0<> NONE inf+/0<> zero-/0<> zero+/0<>"
                      "~0.25E1"
                      "1.0 0.5 1.5 ~0.0025 1.0 1.0 NONE 3.25 inf ~inf nan inf 0.0 0.3 ~0.0")
               (run-sml "val i = Int.toString
fun line l = print (String.concatWith \" \" l ^ \"\\n\")
fun cls c = case c of IEEEReal.NAN => \"nan\" | IEEEReal.INF => \"inf\" | IEEEReal.ZERO => \"zero\"
                    | IEEEReal.NORMAL => \"normal\" | IEEEReal.SUBNORMAL => \"subnormal\"
fun scan s =
    case IEEEReal.scan Substring.getc (Substring.full s) of
      NONE => \"NONE\"
    | SOME ({class, sign, digits, exp}, rest) =>
        String.concat [cls class, if sign then \"-\" else \"+\", String.concat (map i digits), \"/\",
                       i exp, \"<\", Substring.string rest, \">\"]
val _ = line (map scan [\"12.50\", \" \\t~0.0125e3x\", \".5\", \"5.\", \"+100\", \"0.00\", \"-0\", \"1e\", \"1.5e+z\",
                        \"1E+2\", \"1e~2\", \"e5\", \"\", \".\", \"+\", \"1E~320\"])
val _ = line (map scan [\"inf\", \"-INFINITY\", \"infin\", \"~nan\", \"NaN\", \"na\",
                        \"1E99999999999999999999\", \"~1E-99999999999999999999\",
                        \"0E99999999999999999999\"])
val _ = line [case IEEEReal.fromString \"~2.5\" of SOME a => IEEEReal.toString a | NONE => \"NONE\"]
val _ = line (map (fn s => case Real.fromString s of NONE => \"NONE\" | SOME x => Real.toString x)
                  [\"1\", \".5\", \"+1.5\", \"~2.5e~3\", \"1.\", \"1e\", \"e5\", \"  3.25xyz\", \"+infinity\", \"~INF\",
                   \"nan\", \"1E400\", \"1E~400\", \"0.3\", \"~0.0\"])"))))

#+sbcl
(test rounding-modes
  (is (string= (lines "nearest true true true true"
                      "nearest:0.3:true down:0.3:true up:0.3:false zero:0.3:true"
                      "3,~2,1,1,1.0,~0.0,2.0 3,~2,1,1,1.0,~0.0,2.0 3,~2,1,1,1.0,~0.0,2.0 3,~2,1,1,1.0,~0.0,2.0")
               (run-sml "open IEEEReal
fun line l = print (String.concatWith \" \" l ^ \"\\n\")
val b = Bool.toString
fun name m = case m of TO_NEAREST => \"nearest\" | TO_NEGINF => \"down\" | TO_POSINF => \"up\" | TO_ZERO => \"zero\"
fun id x = x
fun under m f = (setRoundingMode m; f () before setRoundingMode TO_NEAREST)
fun third () = id 1.0 / id 3.0
fun minus () = id ~1.0 / id 3.0
val near = third ()
val _ = line [name (getRoundingMode ()),
              b (under TO_POSINF third > near), b (Real.== (under TO_NEGINF third, near)),
              b (under TO_NEGINF minus < ~near), b (Real.== (under TO_ZERO minus, ~near))]
(* conversions from decimals are in the mode, those to decimals to the nearest *)
val _ = line (map (fn m => under m (fn () => name (getRoundingMode ()) ^ \":\" ^ Real.toString 0.3 ^ \":\"
                                     ^ b (Real.== (valOf (Real.fromString \"0.3\"), 0.3))))
                  [TO_NEAREST, TO_NEGINF, TO_POSINF, TO_ZERO])
(* and so is rounding to an integer *)
val _ = line (map (fn m => under m (fn () => String.concatWith \",\"
                                      (Int.toString (Real.round (id 1.3 + id 1.3))
                                       :: Int.toString (Real.round (id ~2.5))
                                       :: Int.toString (Real.toInt TO_NEAREST (id 0.7))
                                       :: LargeInt.toString (Real.toLargeInt TO_NEAREST (id 0.7))
                                       :: map (Real.toString o Real.realRound) [0.7, ~0.2, 1.5])))
                  [TO_NEAREST, TO_NEGINF, TO_POSINF, TO_ZERO])
val _ = setRoundingMode TO_POSINF")))
  ;; The mode is kept for the next SML code, and is never the host's.
  (is (eq :nearest (getf (sb-int:get-floating-point-modes) :rounding-mode)))
  (is (string= (lines "true true")
               (run-sml "fun id x = x
val up = id 1.0 / id 3.0
val mode = IEEEReal.getRoundingMode ()
val _ = IEEEReal.setRoundingMode IEEEReal.TO_NEAREST
val _ = print (Bool.toString (up > id 1.0 / id 3.0) ^ \" \"
               ^ Bool.toString (mode = IEEEReal.TO_POSINF) ^ \"\\n\")")))
  (is (eq :nearest (getf (sb-int:get-floating-point-modes) :rounding-mode))))

(test real-integral-parts-keep-the-sign-of-zero
  (is (string= (lines "~1.0 ~0.0 ~0.0 ~0.0" "0.0 1.0 0.0 0.0" "~0.0 ~0.0 ~0.0 ~0.0"
                      "~3.0 ~2.0 ~2.0 ~2.0" "1E300 1E300 1E300 1E300" "~inf ~inf ~inf ~inf")
               (run-sml "val _ = List.app (fn x => print (String.concatWith \" \"
  (map (fn f => Real.toString (f x)) [Real.realFloor, Real.realCeil, Real.realTrunc, Real.realRound])
  ^ \"\\n\")) [~0.4, 0.4, ~0.0, ~2.5, 1E300, Real.negInf]"))))

(test curried-functions-that-return-local-functions
  ;; A body that simplifies to a function adds no parameters to the worker.
  (is (string= (lines "36" "xvariant") (run-sml "fun f x = fn y => x + y : int;
fun g x = if x > 0 then (fn y => x + y : int) else (fn y => 0);
fun h x y = let val z = x + y : int in fn w => z * w end;
fun k x y = let fun go w = x + y + w : int in go end;
val _ = print (Int.toString (f 1 2 + g 1 2 + h 1 2 3 + k 1 2 3 + foldl (fn (a, b) => a + b) 0 (map (k 1 2) [1,2]) + (f 1 o f 2) 3) ^ \"\\n\");
fun gen P caller =
  let fun vary vlist (SOME n) = if P n then SOME (n ^ caller) else hd vlist
        | vary _ _ = raise Fail caller
  in vary end;
val variant = gen (fn s => size s > 0) \"variant\";
val _ = print (valOf (variant [SOME \"x\"] (SOME \"x\")) ^ \"\\n\");"))))

;;; Found by loading HOL4 (t/hol/)

(test large-words-have-64-bits
  (is (string= (lines "FFFFFFFFFFFFFFFF"
                      "FFFFFFFFFFFFFFFE"
                      "FFFFFFFFFFFFFFFF"
                      "3FFFFFFFFFFFFFFF"
                      "FF"
                      "3FFFFFFFFFFFFFFF"
                      "64"
                      "C8"
                      "5"
                      "1F")
               (run-sml
   "val _ = List.app (fn s => print (s ^ \"\\n\")) [Word64.toString (Word64.toLarge 0wxFFFFFFFFFFFFFFFF), LargeWord.toString (Word8.toLargeX 0wxFE), LargeWord.toString (Word.toLargeX (Word.~ 0w1)), LargeWord.toString (Word.toLarge (Word.~ 0w1)), Word8.toString (Word8.fromLarge 0wx1FF), Word.toString (Word.fromLarge (LargeWord.~ 0w1)), Int.toString LargeWord.wordSize, Word8.toString 0w200, Word32.toString (Word32.fromLargeWord (Word64.fromLargeInt (IntInf.pow (2, 63) + 5))), valOf (Option.map Word8.toString (Word8.fromString \"1f\"))];"))))

(test packed-words-and-reals
  (is (string= (lines "1020304 8070605 FFFFFFFFF0000001 FFFFFFFFFFFFF000 807060504030201"
                      "Subscript"
                      "0 0 0 0 EF BE AD DE"
                      "true true true true true true true true true true true"
                      "3FB999999999999A"
                      "true")
               (run-sml
   "fun p s = print (s ^ \"\\n\");
val v = Word8Vector.fromList (map Word8.fromInt [1,2,3,4,5,6,7,8,0xF0,0,0,1]);
val _ = p (String.concatWith \" \" [LargeWord.toString (PackWord32Big.subVec (v, 0)), LargeWord.toString (PackWord32Little.subVec (v, 1)), LargeWord.toString (PackWord32Big.subVecX (v, 2)), LargeWord.toString (PackWord16Big.subVecX (v, 4)), LargeWord.toString (PackWord64Little.subVec (v, 0))]);
val _ = p ((PackWord64Big.subVec (v, 1); \"?\") handle Subscript => \"Subscript\");
val a = Word8Array.array (8, 0w0);
val _ = PackWord32Little.update (a, 1, 0wxDEADBEEF);
val _ = p (String.concatWith \" \" (map Word8.toString (Word8Array.foldr op:: [] a)));
val xs = [0.0, ~0.0, 1.0, ~2.5, Real.minPos, Real.maxFinite, Real.minNormalPos, 1E~310, Real.posInf, Real.negInf, 0.1];
val _ = p (String.concatWith \" \" (map (fn x => Bool.toString (let val y = PackRealBig.fromBytes (PackRealBig.toBytes x) val z = PackRealLittle.fromBytes (PackRealLittle.toBytes x) in Real.== (x, y) andalso Real.== (x, z) andalso Real.signBit x = Real.signBit y end)) xs));
val _ = p (String.concat (map (StringCvt.padLeft #\"0\" 2 o Word8.toString) (Word8Vector.foldr op:: [] (PackRealBig.toBytes 0.1))));
val _ = p (Bool.toString (Real.isNan (PackRealBig.fromBytes (PackRealBig.toBytes (0.0/0.0)))));"))))

(test fields-of-an-unresolved-flexible-record-are-polymorphic
  ;; HOL's src/portableML/HOLPP.sml.  The rest of the record stays the same type.
  (is (string= (lines "1,1,x,x")
               (run-sml
   "fun outer () = let
  fun gather acc (f as {elem, close, ...}) = if close () then rev acc else sep2 (elem () :: acc) f
  and sep2 acc (f as {sep, close, ...}) = if close () then rev acc else (sep (); gather acc f)
  val n = ref 3
  fun close () = (n := !n - 1; !n < 0)
  fun attrs f : 'a list = gather [] {elem = f, sep = fn () => (), close = close}
  val a = gather [] {elem = fn () => 1, sep = fn () => (), close = close}
  val _ = n := 3
  val b = attrs (fn () => \"x\")
in (a, b) end;
val (a, b) = outer ();
val _ = print (String.concatWith \",\" (map Int.toString a @ b) ^ \"\\n\");"))))

(test infix-constructor-as-an-argument
  ;; As the value of a structure's last binding (HOL's src/portableML).
  (is (string= (lines "2"
                      "3")
               (run-sml
   "structure H = struct open List val a = foldr op:: [] [1, 2] end;
val _ = print (Int.toString (length H.a) ^ \"\\n\");
val c = op:: val _ = print (Int.toString (hd (c (3, []))) ^ \"\\n\");"))))

(test open-brings-substructures-into-scope
  ;; `open P open U', where U is a structure of P (HOL: `open Parse open Unicode').
  (is (string= (lines "10"
                      "10 7 100 8 1 7 1 200 10 100 50"
                      "100"
                      "56")
               (run-sml
   "structure P :> sig structure U : sig val v : int structure C : sig val i : int end end val w : int end = struct structure U = struct val v = 1 structure C = struct val i = 7 end end val w = 2 end;
structure Q = struct structure U = struct val v = 100 val ++ = 5 end end;" 
   "open P; open U; val f = v; val g = C.i;
val _ = print (Int.toString (f + g + w) ^ \"\\n\");" 
   "fun p s = print (s ^ \"\\n\");
val a = let open P open U in v + C.i + w end;
val b = let open P open U open C in i end;
val c = let open P Q open U in v end;
structure S = struct open P open U val x = v + C.i structure T = struct open C val y = i end end;
structure S2 = struct local open P in open U end val z = v end;
functor F (X : sig structure U : sig val v : int end end) = struct open X open U val k = v * 2 end;
structure FQ = F (Q);
functor G (X : sig end) = struct open P open U val k = v * 3 + C.i end;
structure GG = G (struct end);
val d = let structure A = P structure A = Q in A.U.v end;
val e = let open P structure U = struct val v = 50 end open U in v end;
val _ = p (String.concatWith \" \" (map Int.toString [a, b, c, S.x, S.v, S.T.y, S2.z, FQ.k, GG.k, d, e]));
open P Q; open U; val h = v;
val _ = p (Int.toString h);" 
   "structure K = struct open P open U fun k x = x end;
structure L = struct local open K in open C val m = v + i end end;
open K; val r = v + 40 + L.m + L.i; val _ = print (Int.toString r ^ \"\\n\");"))))

(test open-replaces-a-structure-of-the-same-name
  ;; HOL's Overlay.sml: `open Kernel' replaces Thm by one with fewer members.
  (is (string= (lines "a16b9")
               (run-sml
   "structure A = struct structure D = struct val hash = 99 val deep = 8 end val hash = 5 val y = 6 end;
structure Kern = struct structure A = struct structure D = struct val deep = 9 end val y = 7 end end;
open Kern;" 
   "fun f hash = let open A open D in hash ^ Int.toString (y + deep) end;
fun g hash = let open A.D in hash ^ Int.toString deep end;
val _ = print (f \"a\" ^ g \"b\" ^ \"\\n\");"))))

(test constructors-opened-in-a-functor-from-another-unit
  ;; RedPRL's RefinerKit: the values of `>>' are flat, unlike those of the
  ;; constructors that a functor's body declares.
  (is (string= (lines "okok" "okok")
               (run-sml
   "signature SEQ = sig type h datatype jdg = >> of h * int val mk : int -> jdg end
structure Sequent :> SEQ = struct type h = string datatype jdg = >> of h * int infix >> fun mk n = \"a\" >> n end
signature SG = sig type t end"
   "functor Kit (Sig : SG) = struct open Sequent end;
functor R (Sig : SG) = struct structure Kit = Kit (Sig) open Kit infix 2 >> fun f (_ >> a) = \"ok\" end;
functor R3 (Sig : SG) = struct structure Kit = R (Sig) open Kit infix 2 >> fun f s = (fn _ >> a => \"ok\") s fun g (h >> n) = h >> (n + 1) end;
structure X = R (type t = int) structure Z = R3 (type t = int);
val _ = print (X.f (Sequent.mk 4) ^ Z.f (Z.g (Sequent.mk 4)) ^ \"\\n\");
val _ = print ((case Z.g (Sequent.mk 4) of Z.>> (_, 5) => \"ok\" | _ => \"bad\") ^ (case Z.g (Sequent.mk 4) of Sequent.>> (_, 5) => \"ok\" | _ => \"bad\") ^ \"\\n\");"))))

(test constructors-hidden-in-a-substructure-stay-hidden
  ;; MLton: Region.Wrap's T is not Longid's, whatever opens Region.Wrap.
  (is (string= (lines "2 A")
               (run-sml
   "signature REGION = sig type t structure Wrap : sig type 'a t val node : 'a t -> 'a val mk : 'a -> 'a t end end
structure Region : REGION = struct
  datatype t = R
  structure Wrap = struct datatype 'a t = T of {node : 'a} | A fun node (T {node}) = node | node A = raise Match fun mk x = T {node = x} end
end"
   "functor Longid (S : sig type id end) = struct
  datatype node = T of {ids : S.id list, id : S.id}
  datatype a = A of string
  structure Wrap = Region.Wrap
  open Wrap
  fun long (ids, id) = mk (T {ids = ids, id = id})
  val a = A \"A\"
end"
   "structure X = Longid (type id = int)
val X.T {id, ...} = X.node (X.long ([1], 2))
val X.A a = X.a
val () = print (Int.toString id ^ \" \" ^ a ^ \"\\n\")"))))

(test functors-applied-in-functors-are-those-of-the-declaration
  ;; MLton has several functors Shrink, TypeCheck and Simplify.
  (let ((old "functor F (S : sig end) = struct val x = \"old\" end
structure T = struct val y = \"old\" end
functor G (S : sig end) = struct structure I = F (S) val x = I.x ^ T.y end
functor F (S : sig end) = struct structure I = F (S) val x = \"new\" ^ I.x end")
        (new "functor F (S : sig end) = struct structure I = F (S) val x = \"newer\" ^ I.x end
structure T = struct val y = \"new\" end")
        (use "structure H = G (struct end) structure F = F (struct end)
val () = print (H.x ^ \" \" ^ F.x ^ \"\\n\")"))
    (is (string= (lines "oldold newernewold") (run-sml old new use)))
    (is (string= (lines "oldold newernewold")
                 (run-sml (format nil "~A~%~A~%~A" old new use))))))

(test functors-with-another-name
  ;; An extension of SML/NJ, which MLB files need.
  (is (string= (lines "ok5")
               (run-sml
   "functor F (val a : int) = struct val b = a datatype t = T of int end"
   "functor G = F and H = F functor K (val a : int) = struct structure I = G (val a = a) end"
   "functor G () = struct end structure X = H (val a = 5) structure Y = K (val a = 6)
val () = print ((case Y.I.T 1 of Y.I.T 1 => \"ok\" | _ => \"bad\") ^ Int.toString X.b ^ \"\\n\")"))))

(test built-in-constructors-by-long-names
  ;; The ML Kit: `op ::' of one pattern; List.:: and the like are what no
  ;; declaration may bind again.
  (dolist (structure '("structure K = List" "structure K = struct datatype list = datatype list end"
                       "structure K = struct open List end"))
    (is (string= (lines "5" "1" "12" "2" "7")
                 (run-sml structure
   "fun f (K.:: (x, _)) = x | f K.nil = 0
val () = print (Int.toString (f [5]) ^ \"\\n\")
val r = K.:: (1, [2])
val () = print (Int.toString (hd r) ^ \"\\n\")
functor F () = struct fun f (K.:: (x, _)) = x | f K.nil = 0 val r = K.:: (1, [2]) open K val s = 5 :: nil fun g (_ :: _) = 1 | g nil = 0 end
structure X = F () val () = print (Int.toString (hd X.r + X.f [5] + hd X.s + X.g [1]) ^ \"\\n\")
structure B = struct datatype bool = datatype bool datatype ref = datatype ref end
fun g B.true (B.ref x) = x | g B.false (ref x) = ~x
val () = print (Int.toString (g B.true (B.ref 3) + g false (ref 1)) ^ \"\\n\")
functor F () = struct fun f (op :: p) = #1 p | f K.nil = 0 fun g B.true (B.ref x) = x | g B.false (ref x) = ~x val r = B.ref 4 end
structure X = F () val () = print (Int.toString (X.f [3] + X.g true X.r) ^ \"\\n\")
"))))
  (is (string= (lines "0156")
               (run-sml "fun f nil = 0 | f (op :: _) = 1 fun g (op :: p) = #1 p | g _ = 0
fun h (op :: {1 = x, 2 = _}) = x | h [] = 0
val () = print (concat (map Int.toString [f [], f [1], g [5], h [6]]) ^ \"\\n\")"))))

(test structures-named-through-another-name-of-their-parent
  ;; The ML Kit's OpacityElim.
  (dolist (signature '("" ":> sig val g : P.t -> P.t end"))
    (is (string= (lines "ok")
                 (run-sml
   "signature D = sig datatype d = C of int * int | X end
functor DF () = struct datatype d = C of int * int | X end
functor PF (structure D : D) = struct structure D = D datatype t = T of D.d end
structure E = DF () structure P = PF (structure D = E)"
   (format nil "structure O ~A = struct
  structure Q = P structure D = Q.D
  local open D in fun f (C (i, j)) = (case (i, j) of (a, b) => C (b, a)) | f d = d end
  local open Q in fun g (T d) = T (f d) end
end
val () = case O.g (P.T (P.D.C (1, 2))) of P.T (E.C (2, 1)) => print \"ok\\n\" | _ => print \"bad\\n\"" signature))))))

(test locals-in-locals-open-structures
  ;; The ML Kit's CompileDec: what the body of a `local' in a `local' or a
  ;; `let' opens, and the datatypes that it declares.
  (is (string= (lines "23724" "32" "26" "117" "7530 7530" "true" "8")
               (run-sml "structure S = struct val a = 1 fun f x = x + 1 datatype t = P of int * int | Q exception E of int structure T = struct val b = 7 end end
fun p s = print (s ^ \"\\n\")
val i = Int.toString
val () = p (let val a = 5 fun f x = x local val k = 2 in open S val c = k + a end in i (f a) ^ i c ^ i T.b ^ (case P (1, 2) of P (x, y) => i y | Q => \"q\") ^ ((raise E 4) handle E n => i n) end)
functor F (X : sig val z : int structure U : sig val u : int datatype d = D of int * int | N end end) = struct
  local local structure Y = struct val y = X.z fun g n = n + y end in open Y X.U end
        local open X in datatype e = datatype U.d val zz = z end
  in fun h (D (m, n)) = g m + n * zz | h N = u end
  fun k () = let local local open X in open U end in open X.U end in h (D (u, X.z)) + h N end
end
structure FF = F (struct val z = 3 structure U = struct val u = 10 datatype d = D of int * int | N end end)
val () = p (i (FF.k ()))
val () = p (let local structure Z = struct val q = 8 structure W = struct val w = 9 end end in open Z local open W in val v = w end end in i (q + v + W.w) end)
structure G :> sig val r : int end = struct
  local val a = 100 local open S in open T fun f x = x * b end local val b = 3 in fun g x = f x + b + a end in val r = g 2 end
end
val () = p (i G.r)
val x = let local datatype d = A | B of int * int | C of int in datatype e = datatype d  fun mk 0 = A | mk 1 = B (1,2) | mk n = C n end
 fun f A = 0 | f (B (x, y)) = x + y | f (C n) = n in f (mk 0) + 10 * f (mk 1) + 100 * f (mk 5) + 1000 * f (B (3,4)) end
val y = let local val k = 1 in datatype d = A | B of int * int | C of int  fun mk 0 = A | mk 1 = B (k,2) | mk n = C n end
 fun f A = 0 | f (B (x, y)) = x + y | f (C n) = n in f (mk 0) + 10 * f (mk 1) + 100 * f (mk 5) + 1000 * f (B (3,4)) end
val () = print (Int.toString x ^ \" \" ^ Int.toString y ^ \"\\n\")
structure C = struct
 local
  local structure Span :> sig type span val from_int : int -> span val eq_int : span -> int -> bool end =
   struct type span = int fun from_int i = i fun eq_int a b = a = b end
  in open Span end
  fun span (x, _) = from_int x
  fun static c n =
    let val s = 3 in case c of (1, _) => true | _ => if eq_int (span c) (n + 1) then true else false end
 in fun t x y = static x y end
end
val () = print (Bool.toString (C.t (3, 4) 2) ^ \"\\n\")
val () = print (let local structure Z = struct val q = \"8\\n\" end in open Z end in q end)
"))))

(test large-programs-are-compiled-in-pieces
  (uiop:with-temporary-file (:pathname path :stream stream :type "sml")
    (write-string "datatype t = A | B of int * int
val r = ref 0
exception E of int
fun f A = 0 | f (B (x, y)) = (r := !r + 1; x * y)
structure S = struct val x = f (B (2, 3)) fun g n = raise E (n + x) end
val y = S.g 1 handle E n => n + !r
val () = print (Int.toString y ^ \"\\n\")
val () = raise E 5
val () = print \"not reached\\n\"" stream)
    (finish-output stream)
    (dolist (size '(1 20 200000))
      (is (string= (lines "8")
                   (with-output-to-string (*standard-output*)
                     (let ((cl-sml::*sml-artifact-size* size))
                       (handler-case
                        (cl-sml:load-sml-file path :package "SML.PIECES")
                      (cl-sml::sml-raised-exception () nil)))))))))

(test structures-in-expressions-of-functors-open-the-argument
  (is (string= (lines "124 13 104 210" "20 17 130 27 102 104 105 12" "17" "17")
               (run-sml "functor F (X : sig type t val x : t val f : t -> int datatype d = C of int | D exception E of int structure U : sig val u : int end end) = struct
  fun go () = let structure S = struct open X val y = f x fun h (C n) = n | h D = 0 end in S.y + S.h (S.C 4) + S.f S.x + S.U.u end
  fun go2 () = let structure S = X in S.f S.x + (case S.C 3 of S.C n => n | S.D => 0) end
  fun go3 () = let open X structure S = struct open X.U val z = u + 1 end in (raise E 3) handle X.E n => n + S.z end
  fun go4 () = let structure S = struct structure T = X open T.U end in S.u + S.T.U.u + S.T.f S.T.x end
end
structure G = F (struct type t = int val x = 5 fun f n = n * 2 datatype d = C of int | D exception E of int structure U = struct val u = 100 end end)
val () = print (String.concatWith \" \" (map Int.toString [G.go (), G.go2 (), G.go3 (), G.go4 ()]) ^ \"\\n\")
structure X = struct val x = \"wrong\" fun f _ = \"bad\" val other = 1 structure U = struct val u = \"no\" end end
functor Id (Y : sig val x : int val z : int end) = struct val r = Y.x * 10 + Y.z end
functor F (X : sig type t val x : t val f : t -> int datatype d = C of int * int | D | N of int exception E of int structure U : sig val u : int structure V : sig val v : int end end end) = struct
  fun a () = let structure S = struct val x = 7 open X val z = f x end in S.f S.x + S.z end
  fun b () = let structure S = struct open X fun x () = 7 end in S.x () + S.f X.x end
  fun c () = let structure S = struct open X val x = 3 val z = U.u end structure R = Id (S) in R.r end
  fun d () = let structure S = struct local open X in val q = f x datatype e = datatype d end end
    fun k (S.C (m, n)) = m * n | k S.D = 0 | k (S.N n) = n in S.q + k (S.C (3, 4)) + k (S.N 5) + k S.D end
  fun e () = let structure S = struct structure W = struct open X.U end structure Q = W end open S in W.u + Q.V.v + S.W.V.v end
  fun g n = let structure S : sig val h : int -> int structure U : sig val u : int end end = struct open X fun h 0 = n | h m = h (m - 1) + 1 end in S.h 3 + S.U.u end
  fun i () = let structure S = struct open X end in (raise S.E 6) handle X.E n => n end + (let structure S = struct open X end in (raise X.E 6) handle S.E n => n end)
end
structure G = F (struct type t = int val x = 5 fun f n = n * 2 datatype d = C of int * int | D | N of int exception E of int structure U = struct val u = 100 structure V = struct val v = 1 end end end)
val () = print (String.concatWith \" \" (map Int.toString [G.a (), G.b (), G.c (), G.d (), G.e (), G.g 1, G.g 2, G.i ()]) ^ \"\\n\")
functor F (X : sig datatype d = C of int * int | D | N of int end) = struct
  fun d () = let structure S = struct datatype e = datatype X.d end fun k (S.C (m, n)) = m * n | k S.D = 0 | k (S.N n) = n in k (S.C (3, 4)) + k (S.N 5) + k S.D end
end
structure G = F (struct datatype d = C of int * int | D | N of int end)
val () = print (Int.toString (G.d ()) ^ \"\\n\")
functor F (X : sig datatype d = C of int * int | D | N of int end) = struct
  fun d () = let structure S = struct datatype e = datatype X.d fun k (C (m, n)) = m * n | k D = 0 | k (N n) = n end in S.k (S.C (3, 4)) + S.k (S.N 5) + S.k S.D end
end
structure G = F (struct datatype d = C of int * int | D | N of int end)
val () = print (Int.toString (G.d ()) ^ \"\\n\")
"))))

(test programs-that-exit-delete-their-compiled-code
  (uiop:with-temporary-file (:pathname artifact :keep t)
    (let ((cl-sml::*sml-artifacts* (list artifact)))
      (cl-sml::delete-sml-artifacts))
    (is (not (probe-file artifact)))))

(test rebound-basis-names-in-later-units
  ;; Names whose basis binding the compiler knows are not special.
  (let ((definitions "structure Int = struct open Int fun toString (_ : int) = \"mine\" end
fun map _ = \"map\" 
structure Str = struct val size = 5 end")
        (uses "val _ = print (Int.toString 3 ^ map 1 ^ \"\\n\")
functor I () = struct open Int val b = 1 end
structure A = I () val _ = print (A.toString 3 ^ \"\\n\")
functor I2 () = struct local open Int in val x = toString 3 end end
structure A = I2 () val _ = print (A.x ^ \"\\n\")
structure B = struct open Int end val _ = print (B.toString 3 ^ \"\\n\")
functor I3 () = struct open String val b = 1 end
structure C = I3 () val _ = print (Int.toString (C.size \"abc\") ^ C.concat [\"a\", \"b\"] ^ \"\\n\")")
        (expected (lines "minemap" "mine" "mine" "mine" "mineab")))
    (is (string= expected (run-sml definitions uses)))
    (is (string= expected (run-sml (format nil "~A~%~A" definitions uses))))))

(test signatures-mean-what-their-names-did
  ;; MLton: `signature PERVASIVE_REAL = REAL' comes before its own REAL.
  (is (string= (lines "3.03")
               (run-sml
   "signature PR = REAL
signature REAL = sig val z : int end
signature Q = sig structure R : REAL include REAL end
signature REAL = sig val w : int end
functor F (Real : sig include PR val one : real end) = struct
  local open Real in val f = fromLargeInt end
end
structure X = F (open Real val one = 1.0)
functor G (Y : Q) = struct val a = 1 local open Y in val b = z + R.z end end
structure Z = G (val z = 1 structure R = struct val z = 2 end)
val _ = print (Real.toString (X.f 3) ^ Int.toString Z.b ^ \"\\n\")"))))

(test datatypes-replicated-by-let
  ;; MLton's makeDiagEIW: `let datatype z = datatype DiagEIW.t in ... end'.
  (is (string= (lines "2" "55" "9true")
               (run-sml
   "structure S = struct
structure D = struct datatype t = Er | Ig | Wa of int end
fun f d = SOME (let datatype z = datatype D.t in case d of Er => [Er, Ig] | Ig => [Ig, Wa 1] | Wa n => [Wa n, Er] end)
end
val _ = print (Int.toString (length (valOf (S.f (S.D.Wa 3)))) ^ \"\\n\")
functor F (X : sig datatype u = P of int | Q end) = struct
  datatype v = V of int * int | W
  fun g x = let datatype z = datatype X.u in case x of P n => n | Q => 0 end
  fun h x = let datatype z = datatype v in case x of V (a, b) => V (b, a) | W => V (1, 2) end
end
structure Y = struct datatype u = P of int | Q end
structure X = F (Y)
val _ = print (Int.toString (X.g (Y.P 4) + (case X.h (X.V (1, 5)) of X.V (a, b) => a * 10 + b | _ => 0)) ^ \"\\n\")
fun k x = let datatype l = L of int | N in let fun L2 y = L y datatype l2 = datatype l in case L2 x of L n => n | N => 0 end  end
fun m x = let val LESS2 = 1 datatype o' = datatype General.order datatype b = datatype bool in case x of LESS => true | _ => false end
val _ = print (Int.toString (k 9) ^ Bool.toString (m LESS) ^ \"\\n\")"))))

(test local-structures-do-not-replace-outer-ones
  ;; HOL's theory scripts: `local structure Parse = struct open Parse ... end in
  ;; ... end'.
  (is (string= (lines "innerinner outer outeru outer"
                      "inner2outer"
                      "outeru")
               (run-sml
   "structure P = struct val t = \"outer\" val u = \"u\" datatype d = D end;" 
   "local structure P = struct open P val t = \"inner\" end val T = P.t in val a = P.t ^ T end;
val b = P.t;
val c = P.t ^ P.u;
fun f () = P.t;
val _ = print (a ^ \" \" ^ b ^ \" \" ^ c ^ \" \" ^ f () ^ \"\\n\");
structure S = struct local structure P = struct open P val t = \"inner2\" end in val x = P.t end val y = P.t end;
val _ = print (S.x ^ S.y ^ \"\\n\");" 
   "val _ = print (P.t ^ P.u ^ \"\\n\");"))))

(test scopes-of-local-and-let-declarations
  (is (string= (lines "B.x A.y B.U.u"
                      "L.x"
                      "in A.x A.y A.U.u"
                      "A.x"
                      "22"
                      "5"
                      "1211"
                      "11"
                      "56"
                      "87A.x"
                      "2"
                      "A.x!A.x!?arg!arg!?"
                      "7"
                      "330"
                      "A.U.u'A.x"
                      "Outer.A.xA.yOuter.A.xA.U.uA.x"
                      "2"
                      "s"
                      "s25"
                      "u'k"
                      "x?x")
               (run-sml
   "fun p s = print (s ^ \"\\n\");
structure A = struct val x = \"A.x\" val y = \"A.y\" structure U = struct val u = \"A.U.u\" end end;
structure B = struct val x = \"B.x\" structure U = struct val u = \"B.U.u\" end end;
val _ = p (let open A open B in x ^ \" \" ^ y ^ \" \" ^ U.u end);
val _ = p (let structure L = struct val x = \"L.x\" end open L in x end);
val _ = p (let structure A = struct open A val x = \"in \" ^ x end in A.x ^ \" \" ^ A.y ^ \" \" ^ A.U.u end);
val _ = p (A.x);
local val x = 1 in val x = x + 1 val y = x fun f () = x end;
val _ = p (Int.toString y ^ Int.toString (f ()));
local val a = 1 in val a = 2 local val b = 3 in val c = a + b end end;
val _ = p (Int.toString c);
structure M = struct structure X = struct val a = 1 end structure S = X structure X = struct val a = 2 end val b = S.a val c = X.a structure Z = S end;
val _ = p (Int.toString (M.b * 100 + M.c * 10 + M.Z.a) ^ Int.toString M.S.a);
structure X = struct val a = 1 end structure S = X structure X = struct val a = 2 end val b = S.a;
val _ = p (Int.toString (b * 10 + S.a));
val _ = p (Int.toString let structure X = struct val a = 5 end structure S = X structure X = struct val a = 6 end in S.a * 10 + X.a end);
local local structure A = struct val z = 7 end in structure C = struct val z = A.z + 1 structure D = A end end in structure E = C val w = C.D.z end;
val _ = p (Int.toString (E.z * 10 + w) ^ A.x);
local structure C = struct val v = 1 end in structure G = struct val g = C.v end end open G val gg = g + G.g;
val _ = p (Int.toString gg);
functor F (T : sig val x : string end) = struct local structure A = struct open T val k = x ^ \"!\" end in val r = A.k val s = let structure A = struct val k = A.k ^ \"?\" end in A.k end end end;
structure R = F (A); structure R2 = let structure A = struct val x = \"arg\" end in F (A) end;
val _ = p (R.r ^ R.s ^ R2.r ^ R2.s);
local structure A : sig datatype t = P of int | Q val h : t -> int end = struct datatype t = P of int | Q fun h (P n) = n | h Q = 0 end open A in val pq = h (P 3) + h Q + (case P 4 of P n => n | Q => 0) end;
val _ = p (Int.toString pq);
fun mk n = let structure S = struct val k = n fun g () = k end structure T = S open T in fn () => S.k + T.k + g () end;
val m1 = mk 1 val m2 = mk 10; val _ = p (Int.toString (m1 () * 100 + m2 ()));
local open A structure U = struct open U val u = u ^ \"'\" end in val uu = U.u ^ x end; val _ = p uu;
structure Outer = struct structure A = struct open A val x = \"Outer.A.x\" end val t = A.x ^ A.y local open A in val q = x end end;
val _ = p (Outer.t ^ Outer.q ^ Outer.A.U.u ^ A.x);
exception Ex; local exception Ex structure A = struct exception Ex end in fun r () = raise A.Ex val h = (r (); 0) handle Ex => 1 | A.Ex => 2 end; val _ = p (Int.toString h);" 
   "structure A = struct structure U = struct datatype t = K of int | J end end;
val _ = p (let open A structure U = struct datatype t = K of string end in case U.K \"s\" of U.K s => s end);
local open A structure U = struct datatype t = K of string end in val a = case U.K \"s2\" of U.K s => s end;
val _ = p (a ^ Int.toString (let open A in case U.K 5 of U.K n => n | U.J => 0 end));
local open A structure U = struct open U val u = \"u'\" end in val uu = U.u ^ (case U.K 1 of U.K n => \"k\" | _ => \"\") end; val _ = p uu;
functor F (T : sig val x : string end) = struct structure A = struct val k = T.x end val s = let structure A = struct val k = A.k ^ \"?\" end in A.k end val z = A.k end;
structure R = F (struct val x = \"x\" end); val _ = p (R.s ^ R.z);"))))

(test scopes-in-functor-bodies-and-of-local-bindings
  (is (string= (lines "vuxx"
                      "xvxuv'xv"
                      "xv xu xv"
                      "oldnewnew"
                      "410"
                      "3 2 4 3"
                      "10"
                      "3")
               (run-sml
   "fun p s = print (s ^ \"\\n\");
functor Fc (T : sig val x : string structure U : sig val u : string end end) = struct
 structure A = struct val k = T.x structure V = struct val v = \"v\" end end
 val c = let open A T in V.v ^ U.u ^ k ^ x end
end;
structure R = Fc (struct val x = \"x\" structure U = struct val u = \"u\" end end); val _ = p R.c;
functor Fd (T : sig val x : string structure U : sig val u : string end end) = struct
 structure A = struct val k = T.x structure V = struct val v = \"v\" end end
 val a = let structure S = A in S.k ^ S.V.v end
 val b = let structure S = T in S.x ^ S.U.u end
 val d = let open A structure V = struct open V val v = v ^ \"'\" end in V.v end
 local structure S = A in val f = S.k ^ S.V.v end
end;
structure R = Fd (struct val x = \"x\" structure U = struct val u = \"u\" end end); val _ = p (R.a ^ R.b ^ R.d ^ R.f);" 
   "functor F (T : sig val x : string structure U : sig val u : string end end) = struct
 structure A = struct val k = T.x structure V = struct val v = \"v\" end end
 val a = let structure S = A in S.k ^ S.V.v end
 val b = let structure S = T in S.x ^ S.U.u end
 local structure S = A in val f = S.k ^ S.V.v end
end;
structure R = F (struct val x = \"x\" structure U = struct val u = \"u\" end end);
val _ = p (String.concatWith \" \" [R.a, R.b, R.f]);
local fun f 0 = \"old\" | f n = f (n - 1) in val g = f 3 fun f 0 = \"new\" | f n = f (n - 1) val h = f 3 end;
val _ = p (g ^ h ^ f 1);
local datatype t = A | B of int val n = 1 in datatype t = A of int | B val z = (case A 3 of A k => k | B => 0) + n val n = 10 val w = n end;
val _ = p (Int.toString (z * 100 + w));
local val (a, b) = (1, 2) in val (b, c) = (a + b, b) fun f a = a + b val rec q = fn 0 => b | n => q (n - 1) end;
val _ = p (String.concatWith \" \" (map Int.toString [b, c, f 1, q 2]));
local val y = 1 structure Y = struct val y = 5 end in open Y val r = y end; val _ = p (Int.toString (r + y));
local val y = 1 in structure Z = struct val y = y + 1 val z = y end val yy = y + Z.z end; val _ = p (Int.toString yy);"))))

(test fun-may-reuse-a-constructor-s-name
  ;; The derived form is `val rec TM = ...', which would raise Bind; every other
  ;; system makes TM a variable (HOL's Parse.sml: "remove constructor status").
  (is (string= (lines "re11c"
                      "3r")
               (run-sml
   "datatype t = TM | TOK of string | RE of t;
val g = TM;
structure P = struct
fun TM x = x; fun TOK x = x;
val TM = RE g
val TOK = fn s => RE (TOK s) handle _ => g
val z = case TM of RE _ => \"re\" | _ => \"no\"
fun f TM = 1
end;
val _ = print (P.z ^ Int.toString (P.f (TOK \"a\")) ^ Int.toString (P.f 3) ^ (case TM of TM => \"c\" | _ => \"v\") ^ \"\\n\");
local fun RE x = x + 1 in val y = RE 2 end;
val _ = print (Int.toString y ^ (case RE TM of RE _ => \"r\" | _ => \"s\") ^ \"\\n\");"))))

(test system-errors-permissions-times-and-links
  (is (string= (lines "noent:No such file or directory"
                      "1000000007"
                      "true true false false"
                      "truetruetrue"
                      "SysErr"
                      "true"
                      "true"
                      "cannot rename nope to s2/x")
               (run-sml
   "fun p s = print (s ^ \"\\n\");
val _ = p (case OS.syserror \"noent\" of SOME e => OS.errorName e ^ \":\" ^ OS.errorMsg e | NONE => \"?\");
val f = OS.FileSys.tmpName (); val s = TextIO.openOut f; val _ = TextIO.closeOut s;
val _ = OS.FileSys.setTime (f, SOME (Time.fromSeconds 1000000007));
val _ = p (Time.fmt 0 (OS.FileSys.modTime f));
val _ = OS.Process.system (\"chmod 400 \" ^ f ^ \"; rm -f \" ^ f ^ \".ln; ln -s \" ^ f ^ \" \" ^ f ^ \".ln\");
val _ = p (String.concatWith \" \" (map (Bool.toString o (fn m => OS.FileSys.access (f, m))) [[], [OS.FileSys.A_READ], [OS.FileSys.A_EXEC], [OS.FileSys.A_READ, OS.FileSys.A_EXEC]]));
val _ = p (Bool.toString (OS.FileSys.readLink (f ^ \".ln\") = f) ^ Bool.toString (OS.FileSys.fileId f = OS.FileSys.fileId (f ^ \".ln\")) ^ Bool.toString (OS.FileSys.compare (OS.FileSys.fileId f, OS.FileSys.fileId \"/\") = GREATER));
val _ = (OS.FileSys.readLink f; ()) handle OS.SysErr (_, NONE) => p \"SysErr\";
val t = Time.now (); val _ = OS.Process.sleep (Time.fromMilliseconds 50); val _ = p (Bool.toString (Time.toMilliseconds (Time.- (Time.now (), t)) >= 50));
val _ = OS.FileSys.remove f;" 
   "val d = OS.FileSys.tmpName (); val _ = OS.FileSys.remove d handle _ => ();
val _ = OS.FileSys.mkDir d; val back = OS.FileSys.getDir (); val _ = OS.FileSys.chDir d; val _ = OS.FileSys.mkDir \"sub\";
val s = TextIO.openOut \"sub/a.txt\"; val _ = TextIO.closeOut s;
val _ = OS.FileSys.rename {old = \"sub/a.txt\", new = \"./sub/b\"};
val _ = OS.FileSys.rename {old = \"sub\", new = \"s2\"};
val _ = print (Bool.toString (OS.FileSys.access (\"s2/b\", [])) ^ \"\\n\");
val _ = OS.FileSys.rename {old = \"nope\", new = \"s2/x\"} handle OS.SysErr (m, _) => print (m ^ \"\\n\");
val _ = (OS.FileSys.remove \"s2/b\"; OS.FileSys.rmDir \"s2\"; OS.FileSys.chDir back; OS.FileSys.rmDir d);"))))

;;; The rest of the Basis

(test strings-from-c-text
  (is (string= (lines "\"\""
                      "\"a\\nAgAA2\\^Zend?'\""
                      "NONE"
                      "\"ab\""
                      "\"a\""   ; the Basis takes no bare "
                      "\"\\\\x\""
                      "\"tab\""
                      "NONE"
                      "\"x\""
                      "\"ab\\nAc\""
                      "xy2"
                      "\"\\t\"")
               (run-sml
   "fun show NONE = \"NONE\" | show (SOME s) = \"\\\"\" ^ String.toString s ^ \"\\\"\";
val _ = app (fn s => print (show (String.fromCString s) ^ \"\\n\")) [\"\", \"a\\\\n\\\\x41g\\\\101\\\\1012\\\\^Zend\\\\?\\\\'\", \"\\\\q\", \"ab\\\\q\", \"a\\\"b\", \"\\\\\\\\x\", \"tab\\tx\", \"\\\\\", \"x\\\\\"];
val _ = print (case StringCvt.scanString String.scan \"ab\\\\n\\\\065\\\\   \\\\c\\nrest\" of s => show s ^ \"\\n\");
val _ = print (case String.scan List.getItem (explode \"xy\\001z\") of SOME (s, r) => s ^ Int.toString (length r) ^ \"\\n\" | NONE => \"NONE\\n\");
val _ = print (show (Text.String.fromCString \"\\\\t\") ^ \"\\n\");"))))

(test readers-and-writers
  ;; PrimIO, and StreamIO's streams on readers and writers of the program's or
  ;; taken from files.
  (is (string= (lines "pre hello\\n|world\\n|true"
                      "0"
                      "abc,def,ghi,jk,x,closed"
                      "log StreamIO.output"
                      "zz,closed"
                      "29"
                      "truetrue"
                      "5"
                      "34"
                      "9"
                      "line 14"
                      "two\\nline three\\nfour\\n0"
                      "one8 34 26"
                      "\\nline two\\nline three\\nfour\\n"
                      "taken"
                      "3"
                      "31"
                      "badinputno"
                      "no positions"
                      "blocks"
                      "blocks"
                      "nn2-nn-"
                      "true")
               (run-sml
   "fun p s = print (s ^ \"\\n\");
structure S = TextIO.StreamIO;
val rd = TextPrimIO.openVector \"hello\\nworld\\n\";
val f = S.mkInstream (rd, \"pre \");
val (l, f') = valOf (S.inputLine f); val (rest, f2) = S.inputAll f';
val _ = p (String.toString l ^ \"|\" ^ String.toString rest ^ \"|\" ^ Bool.toString (S.endOfStream f2));
val log = ref [] : string list ref;
val wr = TextPrimIO.WR {name = \"log\", chunkSize = 8, writeVec = SOME (fn s => let val n = Int.min (3, CharVectorSlice.length s) in log := CharVectorSlice.vector (CharVectorSlice.subslice (s, 0, SOME n)) :: !log; n end),
 writeArr = NONE, writeVecNB = NONE, writeArrNB = NONE, block = NONE, canOutput = NONE, getPos = NONE, setPos = NONE, endPos = NONE, verifyPos = NONE, close = fn () => log := \"closed\" :: !log, ioDesc = NONE};
val out = S.mkOutstream (wr, IO.BLOCK_BUF);
val _ = (S.output (out, \"abcde\"); p (Int.toString (length (!log))); S.output1 (out, #\"f\"); S.output (out, \"ghijk\"); S.output (out, \"x\"); S.closeOut out; S.closeOut out);
val _ = p (String.concatWith \",\" (rev (!log)));
val _ = S.output (out, \"y\") handle IO.Io {cause = IO.ClosedStream, name, function} => p (name ^ \" \" ^ function);
val ios = TextIO.mkOutstream (S.mkOutstream (wr, IO.NO_BUF)); val _ = (log := []; TextIO.output (ios, \"zz\"); TextIO.closeOut ios); val _ = p (String.concatWith \",\" (rev (!log)));
(* files *)
val n = OS.FileSys.tmpName (); val o1 = TextIO.openOut n; val _ = TextIO.output (o1, \"line one\\nline two\\nline three\\n\");
val pos = TextIO.getPosOut o1; val _ = p (Position.toString (S.filePosOut pos));
val (TextPrimIO.WR w, mode) = S.getWriter (TextIO.getOutstream o1); val _ = p (Bool.toString (#name w = n) ^ Bool.toString (mode = IO.BLOCK_BUF));
val _ = p (Int.toString (valOf (#writeArr w) (CharArraySlice.full (CharArray.fromList (explode \"four\\n\"))))); val _ = p (Position.toString (valOf (#getPos w) ())); val _ = #close w ();
val i1 = TextIO.openIn n; val l1 = TextIO.inputLine i1; val g = TextIO.getInstream i1; val _ = p (Position.toString (S.filePosIn g)); val (x, g2) = S.inputN (g, 5); val _ = p (x ^ Position.toString (S.filePosIn g2));
val (TextPrimIO.RD r, buffered) = S.getReader g2; val _ = p (String.toString buffered ^ Int.toString (size (valOf (#readVec r) 10)));
val _ = valOf (#setPos r) (Position.fromInt 5); val _ = p (valOf (#readVec r) 3 ^ Position.toString (valOf (#getPos r) ()) ^ \" \" ^ Position.toString (valOf (#endPos r) ()) ^ \" \" ^ Int.toString (valOf (#avail r ())));
val h = S.mkInstream (TextPrimIO.RD r, \"\"); val _ = p (String.toString (#1 (S.inputAll h))); val _ = S.closeIn h;
val _ = (S.getReader g2; ()) handle IO.Io {cause = IO.ClosedStream, ...} => p \"taken\";
val bi = BinIO.openIn n; val bs = BinIO.getInstream bi; val (_, bs) = BinIO.StreamIO.inputN (bs, 3); val _ = p (Position.toString (BinIO.StreamIO.filePosIn bs)); val (BinPrimIO.RD br, v) = BinIO.StreamIO.getReader bs; val _ = p (Int.toString (Word8Vector.length v)); val _ = #close br ();
val _ = OS.FileSys.remove n;
val bad = S.mkInstream (TextPrimIO.RD {name = \"bad\", chunkSize = 1, readVec = SOME (fn _ => raise Fail \"no\"), readArr = NONE, readVecNB = NONE, readArrNB = NONE, block = NONE, canInput = NONE, avail = fn () => NONE, getPos = NONE, setPos = NONE, endPos = NONE, verifyPos = NONE, close = fn () => (), ioDesc = NONE}, \"ok\");
val (a, bad') = S.input bad; val _ = p (a ^ (S.input bad'; \"?\") handle IO.Io {name, function, cause = Fail m} => name ^ function ^ m);
val _ = (S.filePosIn bad; ()) handle IO.Io {cause = IO.RandomAccessNotSupported, ...} => p \"no positions\";
val TextPrimIO.RD a = TextPrimIO.augmentReader (TextPrimIO.RD {name = \"nb\", chunkSize = 1, readVec = NONE, readArr = NONE, readVecNB = SOME (let val c = ref 0 in fn n => (c := !c + 1; if !c mod 2 = 1 then NONE else SOME (CharVector.tabulate (n, fn _ => #\"n\"))) end), readArrNB = NONE, block = SOME (fn () => p \"blocks\"), canInput = NONE, avail = fn () => NONE, getPos = NONE, setPos = NONE, endPos = NONE, verifyPos = NONE, close = fn () => (), ioDesc = NONE});
val arr = CharArray.array (4, #\"-\"); val _ = p (valOf (#readVec a) 2 ^ Int.toString (valOf (#readArr a) (CharArraySlice.slice (arr, 1, SOME 2))) ^ CharArray.vector arr);
val _ = p (Bool.toString (S.endOfStream (S.mkInstream (TextPrimIO.nullRd (), \"\"))));"))))

(test monomorphic-sequences
  (is (string= (lines "63"
                      "false true false"
                      "6.0"
                      "10.02"
                      "2"
                      "1.564FF"
                      "cdactruefalse"
                      "1"
                      "2")
               (run-sml
   "fun p s = print (s ^ \"\\n\");
val v = IntVector.fromList [3,1,2]; val _ = p (Int.toString (IntVector.foldl op+ 0 v) ^ Int.toString (Vector.sub (v, 0)));
val a = BoolArray.array (3, false); val _ = BoolArray.update (a, 1, true); val _ = p (String.concatWith \" \" (BoolArray.foldr (fn (b, l) => Bool.toString b :: l) [] a));
val s = RealArraySlice.slice (RealArray.tabulate (5, fn i => Real.fromInt i / 2.0), 1, SOME 3); val _ = RealArraySlice.modify (fn x => x + 1.0) s; val _ = p (Real.toString (RealArraySlice.foldl op+ 0.0 s));
val m = RealArray2.tabulate Array2.RowMajor (2, 2, fn (i, j) => Real.fromInt (10*i + j)); val _ = p (Real.toString (RealArray2.sub (m, 1, 0)) ^ Int.toString (RealVector.length (RealArray2.row (m, 0))));
val w = Word32Vector.tabulate (3, Word32.fromInt); val _ = p (Word32.toString (Word32Vector.sub (w, 2)));
val ws = Word64ArraySlice.full (Word64Array.fromList [0w1, 0w2]); val _ = Word64ArraySlice.copyVec {src = Word64VectorSlice.full (Word64Vector.fromList [0w9]), dst = Word64Array.array (3, 0w0), di = 1};
val _ = p (Real64.toString 1.5 ^ Int.toString (valOf FixedInt.precision) ^ LargeWord.toString (LargeWordArray.sub (LargeWordArray.array (1, 0wxFF), 0)));
val c = CharArray2.fromList [explode \"ab\", explode \"cd\"]; val _ = p (CharArray2.row (c, 1) ^ CharArray2.column (c, 0) ^ Bool.toString (c = c) ^ Bool.toString (m = RealArray2.array (0, 0, 1.0)));
val _ = Array2.app Array2.RowMajor (fn x => p (Int.toString x)) (Array2.fromList [[1],[2]]);"))))

(test sized-integers-overflow
  ;; The overloaded operators check the size of the type they are used at.
  (is (string= (lines "Overflow" "Overflow" "Overflow" "Overflow" "Overflow" "Overflow"
                      "2147483646" "~4" "4611686018427387904" "Overflow" "Overflow" "127"
                      "7FFFFFFF 0 7FFFFFFFFFFFFFFF 1073741823" "true true")
               (run-sml
   "fun t f = (print (Int32.toString (f ()) handle Overflow => \"Overflow\"); print \"\\n\");
val max = valOf Int32.maxInt and min = valOf Int32.minInt;
val () = (t (fn () => max + 1); t (fn () => min - 1); t (fn () => max * 2); t (fn () => ~ min); t (fn () => abs min); t (fn () => min div ~1); t (fn () => max - 1); t (fn () => ~7 div 2));
val () = print (Int64.toString (Int64.fromInt (valOf Int.maxInt) + 1) ^ \"\\n\");
val () = print ((Int64.toString (valOf Int64.maxInt + 1) handle Overflow => \"Overflow\") ^ \"\\n\");
fun sum l = Int8.toString (foldl op+ 0 l) handle Overflow => \"Overflow\";
val () = print (sum [100, 28] ^ \"\\n\" ^ sum [100, 27] ^ \"\\n\");
val () = print (String.concatWith \" \" [Word31.toString (0w0 - 0w1), Word31.toString (0wx40000000 * 0w2), Word63.toString (~ 0w1), Int31.toString (valOf Int31.maxInt)] ^ \"\\n\");
val () = print (Bool.toString (~ 0w1 = (0wxFFFFFFFF : Word32.word)) ^ \" \" ^ Bool.toString (~ 0w1 = Word64.notb 0w0) ^ \"\\n\");"))))

(test or-patterns
  (is (string= (lines "1 2 0 30 40 ~1" "h*ll*" "69")
               (run-sml
   "datatype t = A of int | B of int | C | D of t * t;
fun f (A n | B n) = n | f C = 0 | f (D ((A x | B x), (C | D _))) = x * 10 | f (D _) = ~1;
val () = print (String.concatWith \" \" (map (Int.toString o f) [A 1, B 2, C, D (B 3, C), D (A 4, D (C, C)), D (C, C)]) ^ \"\\n\");
val () = print (String.map (fn (#\"a\" | #\"e\" | #\"o\") => #\"*\" | c => c) \"hello\\n\");
val g = fn {x = (1 | 2), y} => y + 1 | {x, y = (3 | 4) : int} => x | _ => 0;
val () = print (Int.toString (g {x=2,y=5}) ^ Int.toString (g {x=9,y=4}) ^ \"\\n\");"))))

(test vector-expressions-and-withtype-in-signatures
  (is (string= (lines "6" "7")
               (run-sml
   "val () = print (Int.toString (Vector.foldl op+ 0 #[1, 2, 3] + Vector.length #[]) ^ \"\\n\");
structure S :> sig datatype t = L of p | N withtype p = t * int val f : p -> int end =
struct datatype t = L of p | N withtype p = t * int fun f (L p, n) = n + f p | f (N, n) = n end;
val () = print (Int.toString (S.f (S.L (S.N, 3), 4)) ^ \"\\n\");"))))

(test variables-named-like-overloaded-identifiers
  (is (string= (lines "3")
               (run-sml
   "structure C = struct fun next {abs, line} = {abs = abs + 1, line = line} end;
val {abs = n, ...} = C.next {abs = 2, line = 1};
val () = print (Int.toString n ^ \"\\n\");"))))

(test structures-an-open-brings-into-a-functor-body
  (is (string= (lines "7" "7")
               (run-sml
   "signature G = sig val from : string -> int val next : int -> int end;
structure Q = struct structure Gen = struct fun from s = size s fun next x = x + 1 end end;
functor Use (include G val z : int) = struct val r = next z end;
functor F (I : sig val z : int end) = struct open Q I structure U = Use (open Gen val z = z) val r = U.r + Gen.from \"ab\" end;
functor F2 (I : sig val z : int end) = struct local open Q in structure U = Use (open Gen val z = I.z) val r = U.r + Gen.from \"ab\" end end;
structure R = F (struct val z = 4 end); structure R2 = F2 (struct val z = 4 end);
val () = print (Int.toString R.r ^ \"\\n\" ^ Int.toString R2.r ^ \"\\n\");"))))

(test replication-of-local-datatypes
  (is (string= (lines "4 3 z" "1" "1")
               (run-sml
   "local datatype p = One of int | Z in structure S = struct datatype q = datatype p val x = One 3 val y = Z end end;
fun show (S.One n) = Int.toString n | show S.Z = \"z\";
val () = print (show (S.One 4) ^ \" \" ^ show S.x ^ \" \" ^ show S.y ^ \"\\n\");
functor F (datatype p = One of int | Z val mk : int -> p) = struct fun g n = case mk n of One k => k | Z => 0 end;
local datatype p = One of int | Z in structure A = F (datatype p = datatype p val mk = One) end;
val () = print (Int.toString (A.g 1) ^ \"\\n\");
structure B = let datatype p = One of int | Z in F (datatype p = datatype p val mk = One) end;
val () = print (Int.toString (B.g 1) ^ \"\\n\");"))))

(test structures-local-to-a-structure
  ;; What they bring by `open' is bound in the rest of the structure's body.
  (is (string= (lines "8 4 100 5" "3 2 9")
               (run-sml
   "structure N = struct
  local structure S = struct datatype t = A of int | B exception E structure T = struct val u = 5 end fun f (A n) = n | f B = 0 end in open S structure Z = S end
  val g = f (A 3) + f B + T.u
  fun h (A n) = n | h B = 1
  val k = h B + ((raise E) handle E => 2) + Z.f (Z.A 1)
  local structure S = struct val f = 100 end in open S end
  val m = f
end;
val () = print (Int.toString N.g ^ \" \" ^ Int.toString N.k ^ \" \" ^ Int.toString N.m ^ \" \" ^ Int.toString N.T.u ^ \"\\n\");
functor G () = struct
  local structure S = struct datatype t = A of int | B fun f (A n) = n | f B = 0 end in open S structure Z = S end
  val g = f (A 3) + f B
  fun h (A n) = n | h B = 1
  val k = h B + Z.f (Z.A 1)
end;
structure G = G (); val () = print (Int.toString G.g ^ \" \" ^ Int.toString G.k ^ \" \" ^ Int.toString (G.f (G.A 9)) ^ \"\\n\");"))))

(test constructors-of-a-functors-argument
  ;; Flat (A), boxed (B, W) and nullary ones, of a structure known only when
  ;; the functor is applied.
  (is (string= (lines "3 7 0 11 -6")
               (run-sml
   "signature T = sig datatype t = A of int * int | B of int | C | W of int * int -> int end;
functor F (structure T : T) = struct
  fun f (T.A (x, y)) = x + y | f (T.B n) = n | f T.C = 0 | f (T.W g) = g (5, 6)
  fun swap (T.A p) = (case p of (x, y) => T.A (y, x)) | swap t = t
  fun diff t = case swap t of T.A (x, y) => x - y | _ => 0
end;
structure T = struct datatype t = A of int * int | B of int | C | W of int * int -> int end;
structure R = F (structure T = T);
val () = print (String.concatWith \" \" (map (Int.toString o R.f) [T.A (1, 2), T.B 7, T.C, T.W op +]) ^ \" -\" ^ Int.toString (R.diff (T.A (3, 9))) ^ \"\\n\");"))))

;;; Programs in files

(test programs-that-check-themselves
  ;; Each prints what it finds wrong, and then "done".
  (dolist (name '("same-name" "basis-corners" "real32"))
    (let ((source (uiop:read-file-string
                   (asdf:system-relative-pathname
                    "cl-sml" (format nil "t/testdata/programs/~A.sml" name)))))
      (is (string= (lines "done") (run-sml source))))))

(test val-rec-with-a-wildcard
  (is (string= (lines "ok!!" "3")
               (run-sml "val rec _ = fn x => x;
val rec (f as g as _) = fn x => x ^ \"!\";
val rec _ = fn x => h x and h = fn 0 => 0 | n => h (n - 1);
structure S = struct val rec _ = fn x => x val y = 3 end;
val () = let val rec _ : int -> int = fn x => x in print (f (g \"ok\") ^ \"\\n\") end;
val () = print (Int.toString (S.y + h 5) ^ \"\\n\");"))))

(test vector-patterns
  ;; #[p, ...] matches a vector of that many elements (SML/NJ, Successor ML).
  (let ((program "datatype t = V of int vector | N;
fun len #[] = 0 | len #[_] = 1 | len #[_, _] = 2 | len _ = 9;
fun f (V #[1, x]) = x | f (V #[x]) = x + 100 | f (V #[x, 2]) = x + 200 | f (V v) = Vector.length v | f N = ~1;
fun g #[SOME (a, b), NONE] = a ^ b | g #[NONE, p as SOME (\"x\", _)] = #2 (valOf p) | g _ = \"?\";
val #[a, b, c] = Vector.tabulate (3, fn i => i * i);
fun swap (p as #[x, y]) = Vector.concat [p, #[y, x]] | swap v = v;
val () = print (String.concatWith \" \" (map Int.toString
  [len #[], len #[()], len #[1.0, 2.0], len #[1, 2, 3], f (V #[1, 7]), f (V #[5]), f (V #[4, 2]), f (V #[4, 3]), f N,
   a + b + c, Vector.foldl (fn (x, n) => 10 * n + x) 0 (swap #[1, 2])]) ^ \"\\n\");
val () = print (g #[SOME (\"a\", \"b\"), NONE] ^ g #[NONE, SOME (\"x\", \"c\")] ^ g #[NONE] ^ \"\\n\");"))
    (is (string= (lines "0 1 2 9 7 105 204 2 -1 5 1221" "abc?")
                 (substitute #\- #\~ (run-sml-with-and-without-trees program))))
    (is (string= (run-sml program) (let ((cl-sml:*sml-ir* nil)) (run-sml program)))))
  (signals error (run-sml "fun f #[1, \"a\"] = 1")))

(test where-structure
  ;; SML/NJ's `where A = B' stands for `where type A.t = B.t' for each t.
  (is (string= (lines "6")
               (run-sml "signature KEY = sig type t val v : t structure D : sig type u end end;
signature TABLE = sig structure Key : KEY structure K2 : KEY type elem val f : Key.t * K2.t * elem -> int end;
structure IntKey : KEY = struct type t = int val v = 3 structure D = struct type u = string end end;
functor F (structure T : TABLE where Key = IntKey and K2 = IntKey and type elem = int) = struct val x = T.f (1, 2, 3) end;
structure T = struct structure Key = IntKey structure K2 = IntKey type elem = int fun f (a, b, c) = a + b + c end;
structure R = F (structure T = T);
val () = print (Int.toString R.x ^ \"\\n\");")))
  (signals error (run-sml "signature S = sig structure A : sig type t end end;
structure B = struct end; signature T = S where A = B;")))

(test an-instances-constructors-hide-those-opened-before
  ;; Those of an earlier compilation unit are known by their symbols, those of
  ;; a functor instance of the unit being compiled only when it runs.
  (is (string= (lines "5 5 7")
               (run-sml "functor R (val n : int) = struct datatype 'a view = $ of string * 'a | V of int infix $ fun mk 0 = V n | mk k = \"k\" $ k end;
structure Syn = struct datatype 'a view = $ of int * 'a | V of int end;"
                        "structure C = R (val n = 7);
infix $;
structure P = struct
  open Syn
  local open C in fun f M = case mk M of _ $ v => v | V n => n end
  fun g M = let open C in case mk M of _ $ v => v | _ => ~1 end
end;
val () = print (Int.toString (P.f 5) ^ \" \" ^ Int.toString (P.g 5) ^ \" \" ^ Int.toString (P.f 0) ^ \"\\n\");"))))
