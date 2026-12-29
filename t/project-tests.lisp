(defpackage #:cl-sml-project-tests
  (:use #:cl #:fiveam #:cl-sml))

(in-package #:cl-sml-project-tests)

(def-suite cl-sml-project-suite
  :description "Programs described by MLB and CM files: src/project.lisp")

(in-suite cl-sml-project-suite)

(defvar *package-counter* 0)

(defun call-with-files (files function)
  "Call FUNCTION with a new directory that holds FILES, a list of names and
contents."
  (let ((directory (uiop:ensure-directory-pathname
                    (merge-pathnames (format nil "cl-sml-project-~36R/" (random (expt 36 8)))
                                     (uiop:temporary-directory)))))
    (unwind-protect
         (progn
           (loop for (name contents) on files by #'cddr
                 for path = (merge-pathnames name directory)
                 do (ensure-directories-exist path)
                    (with-open-file (out path :direction :output)
                      (write-string contents out)))
           (funcall function directory))
      (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore))))

(defmacro with-files ((directory &rest files) &body body)
  `(call-with-files (list ,@files) (lambda (,directory) ,@body)))

(defun item-names (file)
  "The files of the project FILE in order, by name; texts as they are."
  (loop for (kind value) in (sml-project-items file)
        collect (if (eq kind :file) (file-namestring value) value)))

(defun run-project (file)
  "What the program that FILE describes prints."
  (with-output-to-string (*standard-output*)
    (load-sml-project file :package (format nil "SML.PROJECT-TEST-~D" (incf *package-counter*)))))

(test mlb-files
  (with-files (directory
               "main.mlb" "(* a program (* of *) three files *)
$(SML_LIB)/basis/basis.mlb
local
  lib/lib.mlb $(PROJECT_LIB)/lib.mlb
  basis B = bas other.sml end
  open B
in
  ann \"nonexhaustiveMatch ignore\" \"allowFFI true\" in
    \"main.sml\"
  end
  structure Renamed = Lib
  structure Lib and Other
end
last.sml"
               "lib/lib.mlb" "$(SML_LIB)/basis/basis.mlb lib.sig lib.sml"
               "lib/lib.sig" "signature LIB = sig val hello : string end"
               "lib/lib.sml" "structure Lib :> LIB = struct val hello = \"hello\" end"
               "other.sml" "structure Other = struct val world = \"world\" end"
               "main.sml" "val () = print (Lib.hello ^ \" \" ^ Other.world);"
               "last.sml" "val () = print (\", \" ^ Renamed.hello ^ \"\\n\");")
    (let ((*sml-path-variables*
            (list (cons "PROJECT_LIB" (uiop:native-namestring
                                       (merge-pathnames "lib/" directory)))))
          (file (merge-pathnames "main.mlb" directory)))
      ;; lib.mlb is named twice, by two paths, and loaded once.
      (is (equal '("lib.sig" "lib.sml" "other.sml" "main.sml" "structure Renamed = Lib"
                   "last.sml")
                 (item-names file)))
      (is (string= (format nil "hello world, hello~%") (run-project file))))
    (signals error (sml-project-items (merge-pathnames "main.mlb" directory)))))

(test cm-files-are-sorted
  (with-files (directory
               "sources.cm" "Library
  structure Main
is
#if defined(SMLNJ_VERSION) andalso SMLNJ_VERSION >= 110
  main.sml
#else
  missing.sml
#endif
  tree-fn.sml   (* a functor *)
  key.sig : sml
  int-key.sml
  notes.txt : other
  $/basis.cm
  sub/sub.cm (bind:(anchor:top value:.))
"
               "main.sml" "structure Main = struct
  local structure Key = IntKey in structure T = TreeFn (structure K = Key val z = Sub.z) end
  open T
end
val () = print (Main.name ^ \"\\n\")"
               "tree-fn.sml" "functor TreeFn (structure K : KEY val z : int) = struct
  val name = K.name ^ Int.toString z end"
               "key.sig" "signature KEY = sig include sig type t end val name : string end"
               "int-key.sml" "structure IntKey : KEY = struct type t = int val name = \"int\" end"
               "sub/sub.cm" "Group is $top/sub/sub.sml"
               "sub/sub.sml" "structure Sub = struct val z = 7 end")
    (let ((file (merge-pathnames "sources.cm" directory)))
      (let ((names (item-names file)))
        (flet ((before-p (a b)
                 (< (position a names :test #'string=) (position b names :test #'string=))))
          (is (= 5 (length names)))
          (is (string= "sub.sml" (first names)))
          (is (before-p "key.sig" "tree-fn.sml"))
          (is (before-p "key.sig" "int-key.sml"))
          (is (string= "main.sml" (fifth names)))))
      (is (string= (format nil "int7~%") (run-project file))))))

(test cm-files-with-a-functor-and-a-structure-of-one-name
  (with-files (directory
               "main.cm" "Group is a.sml b.sml"
               "a.sml" "structure T = T (val x = 1)
val () = print (Int.toString T.y ^ \"\\n\")"
               "b.sml" "functor T (val x : int) = struct val y = x + 1 end")
    (is (equal '("b.sml" "a.sml") (item-names (merge-pathnames "main.cm" directory))))))

(test cm-files-that-need-each-other
  (with-files (directory
               "bad.cm" "Group is a.sml b.sml"
               "a.sml" "structure A = struct val x = B.x end"
               "b.sml" "structure B = struct val x = A.x end"
               ;; What a signature's `include' may bring is no such need.
               "good.cm" "Group is c.sml d.sml"
               "c.sml" "signature S = sig structure D : sig type t end end
signature S2 = sig include S val x : D.t end"
               "d.sml" "structure D : S = struct structure D = struct type t = int end end")
    (signals error (sml-project-items (merge-pathnames "bad.cm" directory)))
    (is (equal '("c.sml" "d.sml") (item-names (merge-pathnames "good.cm" directory))))))

(test modules-of-a-file
  (flet ((modules (text)
           (multiple-value-list
            (cl-sml::sml-token-modules (coerce (cl-sml::lex-sml text) 'list)))))
    (destructuring-bind (defined mentioned uncertain tokens)
        (modules "functor F (structure A : SA) :> SF where type t = A.t = struct open A structure B = C val x = B.y end
and G () = struct end
local structure H = I in structure J = H and K = F (structure A = L.M) end
signature S = sig structure N : SN val z : N.t end")
      (declare (ignore uncertain tokens))
      (flet ((names (modules) (sort (mapcar #'cdr modules) #'string<)))
        (is (equal '("F" "G" "J" "K" "S") (names defined)))
        (is (equal '("C" "I" "L" "SA" "SF" "SN") (names mentioned)))))))

(test compatibility-structures
  (with-files (directory
               "a.sml" "val r = SMLofNJ.Cont.callcc (fn k => 1 + SMLofNJ.Cont.throw k 41) + 1
val b = CharBuffer.new 1
val () = (CharBuffer.addVec (b, \"ab\"); CharBuffer.add1 (b, #\"c\"))
val v = Unsafe.Array.create (2, 5)
val () = print (Int.toString r ^ CharBuffer.contents b ^ Int.toString (Unsafe.Array.sub (v, 1)) ^ \"\\n\")
val fd = Posix.FileSys.openf (OS.FileSys.fullPath (CommandLine.name ()), Posix.FileSys.O_RDONLY, 0w0)
val () = print (Byte.bytesToString (Posix.IO.readVec (fd, 5)) ^ \"\\n\")")
    (let* ((file (merge-pathnames "a.sml" directory))
           (cl-sml::*sml-command-line* (list (uiop:native-namestring file) "x")))
      (is (string= (format nil "42abc5~%val r~%") (run-project file))))))

(test mlb-files-hide-names
  ;; The ML Kit's Edlib has a List of its own, for itself.
  (with-files (directory
               "lib.mlb" "local $(SML_LIB)/basis/basis.mlb list.sml f.sml in use.sml functor G = F end"
               "list.sml" "structure List = struct fun length _ = 42 end
structure Mine = struct val x = \"lib\" end signature S = sig val a : int end"
               "f.sml" "functor F (X : S) = struct val y = \"lib\" val n = X.a + List.length [] end"
               "use.sml" "structure Lib = struct val n = List.length [1] val x = Mine.x end
signature LIB = S"
               "mine.sml" "structure Mine = struct val x = \"main\" end signature S = sig val b : string end
functor F (X : S) = struct val y = X.b end"
               "main.sml" "structure A = F (val b = \"F\") structure B = G (val a = 1)
structure C : LIB = struct val a = 7 end
val () = app print [Int.toString (List.length [1, 2]), \" \", Int.toString Lib.n, \" \", Lib.x, Mine.x,
  \" \", A.y, \" \", B.y, Int.toString B.n, Int.toString C.a, \"\\n\"]"
               "main.mlb" "$(SML_LIB)/basis/basis.mlb mine.sml lib.mlb main.sml
local basis B = bas local lib.mlb in structure L = Lib end end in open B structure Length = L end last.sml"
               "last.sml" "val () = print (Int.toString Length.n ^ Mine.x ^ \"\\n\")")
    (is (string= (format nil "2 42 libmain F lib437~%42main~%")
                 (run-project (merge-pathnames "main.mlb" directory))))))

(test processes-of-unix-and-posix
  ;; MLton calls the C compiler with them.
  (is (string= "     1	one
     2	two
done
b c
3
0 C8 A FF done
killed
no such program
ok
parent
exec
"
               (run-project (asdf:system-relative-pathname
                             :cl-sml "t/testdata/unix-processes.sml")))))

(test files-of-posix
  (is (string= (format nil "tftftttft 5 2 640~%t none~%")
               (run-project (asdf:system-relative-pathname
                             :cl-sml "t/testdata/posix-files.sml"))))
  (is (= #o104755 (cl-sml::parse-file-mode "-rwsr-xr-x")))
  (is (= #o041776 (cl-sml::parse-file-mode "drwxrwxrwT"))))

(test back-trace-library-of-sml-nj
  ;; RedPRL's frontend.cm names this library where SML/NJ has it.
  (with-files (directory
               "a.sml" "val () = BackTrace.monitor (fn () => print \"here\\n\")"
               "p.cm" "Group is $/basis.cm $smlnj-tdp/back-trace.cm a.sml")
    (is (string= (format nil "here~%") (run-project (merge-pathnames "p.cm" directory))))))
