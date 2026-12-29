;;; Load HOL4 (the submodule HOL/) into cl-sml, module by module.
;;;
;;; HOL's own build is Holmake, a program for Poly/ML and Moscow ML.  This
;;; does the part of it that a single Lisp image needs: it finds each
;;; module's file, loads what the module mentions first (the rule of HOL's
;;; Holdep), translates HOL's extended syntax with HOL's own translator
;;; (tools/parsing/HOLSource.sml, once that is loaded), and runs a theory's
;;; script when a module wants the theory.
;;;
;;; Files that are specific to a host come from *VARIANTS*: this
;;; directory's shims/, then HOL's portable variants.

(defpackage #:cl-sml-hol
  (:use #:cl #:cl-sml)
  (:export #:need #:*hol* #:*package-name* #:*loaded* #:run-sml #:generate-sources
           #:index-sources #:build-theory #:*verbose* #:*work* #:*directories*
           #:load-hol #:make-theories))

(in-package #:cl-sml-hol)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-posix))

(defvar *here* (uiop:pathname-directory-pathname (or *load-truename* *default-pathname-defaults*)))
(defvar *hol* (truename (merge-pathnames "../../HOL/" *here*)))
(defvar *work* (merge-pathnames "../../.cache/hol/" *here*)
  "Where generated files go: lexers, translated sources and theories.")
(defvar *package-name* "SML.HOL")
;; SML-LISP-SOURCE would keep the Lisp code of all of HOL4: a gigabyte.
(setf cl-sml:*record-sml-lisp-source* nil)
(defvar *verbose* t)

;;; Where modules come from.  A name found in an earlier directory hides
;;; the same name in a later one.
(defparameter *directories*
  '("tools/parsing" "tools/util" "tools/Holmake" "tools/Holmake/toml" "tools/Holmake/hfs"
    "tools/mlyacc/mlyacclib"
    "tools-poly/poly" "src/portableML/mosml" "src/portableML/mosml/concurrent"
    "src/portableML/poly" "src/portableML" "src/portableML/monads" "src/portableML/rawtheory"
    "src/portableML/json"
    "src/prekernel" "src/0" "src/thm" "src/tracing/no" "src/tracing" "src/postkernel"
    "src/postkernel/prooftrace" "src/parse" "src/opentheory" "src/bool" "src/1"
    "src/proofman"
    ;; tools/sequences/core-theories
    "src/compute/src" "src/HolSat/sat_solvers/minisat" "src/HolSat/sat_solvers/zc2hs" "src/HolSat"
    "src/taut" "src/marker" "src/q" "src/combin" "src/lite" "src/refute" "src/simp/src/mosml"
    "src/simp/src" "src/metis" "src/meson/src" "src/IndDef" "src/basicProof" "src/relation"
    "src/quotient/src" "src/coretypes" "src/tfl/src" "src/num/theories" "src/num/theories/cv_compute"
    "src/num/reduce/conv" "src/num/reduce/src" "src/num/arith/src" "src/num" "src/num/termination"
    "src/num/extra_theories" "src/unwind" "src/pred_set/src" "src/datatype/record" "src/datatype"
    "src/monad" "src/list/src" "src/quantHeuristics" "src/pattern_matches"
    "src/HolSat/vector_def_CNF" "src/boss/ml_evaluation" "src/opentheory/reader" "src/boss"
    ;; src/parallel_builds/core
    "src/sort" "src/update" "src/bag" "src/res_quan/src" "src/string" "src/n-bit" "src/TeX"
    "src/finite_maps" "src/pred_set/src/more_theories" "src/monad/more_monads" "src/integer"
    "src/search" "src/algebra/base" "src/algebra/construction" "src/rational" "src/real"
    "src/real/analysis" "src/float" "src/floating-point" "src/transfer" "src/coalgebras"
    "src/datatype/inftree" "src/Boolify/src" "src/emit" "src/hol88" "src/HolSmt" "src/HolQbf"
    "src/probability" "src/num/theories/cv_compute/automation"
    "../t/hol"))

(defparameter *variants*
  '(("Arbnumcore" . "src/portableML/poly/") ("Arbintcore" . "src/portableML/poly/")
    ("Susp" . "src/portableML/poly/") ("MD5" . "src/portableML/poly/") ("HFS_NameMunge" . "tools/Holmake/poly/"))
  "Modules that several directories have: the directory to take them from.")

(defparameter *skipped-files*
  '("selftest" "holmake_holpathdb" "holmakebuild" "holmake_interactive" "MakeBigTerm" "theorystats" "MLY_parser1"
    "ScaledTests" "winNT-systeml" "unix-systeml" "yacc.lex" "Mosml" "hmcore" "quse")
  "Files that are not modules of the system, or that a shim replaces.")

(defvar *structures* (make-hash-table :test 'equal) "Structure or functor name -> file.")
(defvar *signatures* (make-hash-table :test 'equal) "Signature name -> file.")
(defvar *loaded* (make-hash-table :test 'equal) "File -> :loading or :loaded.")
(defvar *failed* nil)

(defun file-text (file)
  ;; As cl-sml reads SML: a character for each byte.
  (uiop:read-file-string file :external-format :latin-1))

(defun note (control &rest arguments)
  (when *verbose*
    (format t "~&[hol] ~?~%" control arguments)
    (finish-output)))

;;; A scanner that sees identifiers and symbols, but not comments, strings
;;; and quotations.

(defun id-char-p (c)
  (and (< (char-code c) 128) (or (alphanumericp c) (find c "_'"))))

(defun tokens (text)
  "The identifiers and one-character symbols of TEXT, as (string . column-0-p)."
  (let ((i 0) (n (length text)) (result nil) (line-start 0))
    (flet ((at (k) (if (< (+ i k) n) (char text (+ i k)) #\Nul))
           (looking-at (s) (and (<= (+ i (length s)) n) (string= s text :start2 i :end2 (+ i (length s)))))
           (skip-to (s) (setf i (let ((p (search s text :start2 (min n (1+ i))))) (if p (+ p (length s)) n)))))
      (loop while (< i n)
            do (let ((c (at 0)))
                 (cond
                   ((char= c #\Newline) (incf i) (setf line-start i))
                   ((looking-at "(*")
                    (let ((depth 0))
                      (loop do (cond ((>= i n) (return))
                                     ((looking-at "(*") (incf depth) (incf i 2))
                                     ((looking-at "*)") (decf depth) (incf i 2)
                                      (when (zerop depth) (return)))
                                     (t (when (char= (at 0) #\Newline) (setf line-start (1+ i)))
                                        (incf i))))))
                   ((char= c #\")
                    (incf i)
                    (loop until (or (>= i n) (char= (at 0) #\"))
                          do (incf i (if (char= (at 0) #\\) 2 1)))
                    (incf i))
                   ;; the UTF-8 bytes of the quotation marks
                   ((looking-at (map 'string #'code-char '(#xE2 #x80 #x9C)))
                    (skip-to (map 'string #'code-char '(#xE2 #x80 #x9D))))
                   ((looking-at (map 'string #'code-char '(#xE2 #x80 #x98)))
                    (skip-to (map 'string #'code-char '(#xE2 #x80 #x99))))
                   ((looking-at "``") (incf i) (skip-to "``"))
                   ((char= c #\`) (skip-to "`"))
                   ((and (id-char-p c) (alpha-char-p c))
                    (let ((start i))
                      (loop while (and (< i n) (id-char-p (at 0))) do (incf i))
                      (push (cons (subseq text start i) (= start line-start)) result)))
                   ((member c '(#\Space #\Tab #\Return)) (incf i))
                   (t (push (cons (string c) (= i line-start)) result) (incf i))))))
    (nreverse result)))

(defun definitions (tokens)
  "The structures, functors and signatures that a file of TOKENS declares."
  (let ((structures nil) (signatures nil))
    (loop for (a b) on tokens
          when (and b (cdr a))
            do (cond ((member (car a) '("structure" "functor") :test #'string=)
                      (push (car b) structures))
                     ((string= (car a) "signature") (push (car b) signatures))))
    (values structures signatures)))

(defun local-structures (tokens)
  "The structures that TOKENS declare at any depth, but for those that they
also take from outside, `structure X = X'."
  (let ((declared nil) (taken nil))
    (loop for ((a) (b) (c) (d)) on tokens
          when (and b (string= a "structure"))
            do (if (and (equal c "=") (equal b d)) (push b taken) (push b declared)))
    (set-difference declared taken :test #'string=)))

(defparameter *keywords*
  '("abstype" "and" "datatype" "end" "exception" "fun" "functor" "in" "include" "infix" "infixl"
    "infixr" "let" "local" "nonfix" "open" "signature" "struct" "structure" "type" "val" "sig"
    "eqtype" "where"))

(defparameter *hol-keywords*
  '("Theory" "Ancestors" "Libs" "Theorem" "Triviality" "Definition" "Datatype" "Overload" "Type"
    "Inductive" "CoInductive" "Proof" "Termination" "End" "QED")
  "HOL's additions, which count at the start of a line only.")

(defun references (tokens)
  "The names of structures or functors and of signatures that TOKENS mention,
the first mentioned first."
  (let ((structures nil) (signatures nil) (mode nil) (before "") (previous "") (theory nil))
    (loop for ((token . column-0) (next) (after) (attribute)) on tokens
          do (cond
               ((and column-0 (member token '("Ancestors" "Libs") :test #'string=) theory)
                (setf mode (if (string= token "Libs") :libs :ancestors)))
               ((and column-0 (string= token "Theory"))
                (setf theory t mode nil)
                ;; What HOLSourceExpand.sml opens for `Theory foo', but not
                ;; for `Theory foo[bare]'.
                (unless (and (equal after "[") (equal attribute "bare"))
                  (setf structures (append (list "Parse" "bossLib" "boolLib" "HolKernel" "holTheory")
                                           structures))))
               ((or (member token *keywords* :test #'string=)
                    (and column-0 (member token *hol-keywords* :test #'string=)))
                (setf mode (cond ((string= token "open") :open)
                                 ((string= token "include") :include)
                                 ((string= token "structure") :structure)
                                 ((string= token "signature") :signature))))
               ((string= token ";") (setf mode nil))
               ((not (alpha-char-p (char token 0))))
               ((and mode (string= previous "[")))
               ((eq mode :ancestors) (pushnew (concatenate 'string token "Theory") structures :test #'string=))
               ((member mode '(:open :libs))
                (unless (string= previous ".") (pushnew token structures :test #'string=)))
               ((eq mode :include) (pushnew token signatures :test #'string=))
               ((equal next ".")
                (unless (string= previous ".") (pushnew token structures :test #'string=)))
               ((find (char (if (string= previous "") " " previous) 0) ":>=(")
                (when (and (gethash token *signatures*)
                           (or (string= previous ":") (eq mode :signature)
                               (and (string= previous ">") (string= before ":"))))
                  (pushnew token signatures :test #'string=))
                (when (and (eq mode :structure) (find (char previous 0) "=(") (gethash token *structures*))
                  (pushnew token structures :test #'string=))))
             (setf before previous previous token))
    (values (nreverse structures) (nreverse signatures))))

(defun base-name (file) (pathname-name file))

(defun aliases (tokens)
  "The structures that TOKENS bind to another structure, `structure X = Y'."
  (loop for ((a) (b) (c) (d) (e)) on tokens
        when (and (equal a "structure") (equal c "=") d (alpha-char-p (char d 0))
                  (string/= d "struct") (not (equal e "(")))
          collect b))

(defun index-file (file)
  (multiple-value-bind (structures signatures) (definitions (tokens (file-text file)))
    ;; A new name for a structure (as in Overlay, for the kernel's) does not
    ;; make the file the one to load for it.
    (dolist (name (set-difference structures (remove (base-name file) (aliases (tokens (file-text file)))
                                                     :test #'string=)
                                  :test #'string=))
      (unless (gethash name *structures*) (setf (gethash name *structures*) file)))
    (dolist (name signatures)
      (unless (gethash name *signatures*) (setf (gethash name *signatures*) file)))))

(defun source-files (directory)
  (sort (remove-if (lambda (file)
                     (or (member (base-name file) *skipped-files* :test #'string=)
                         (uiop:string-suffix-p (base-name file) "Script")
                         (let ((dir (cdr (assoc (base-name file) *variants* :test #'string=))))
                           (and dir (string/= (pathname-type file) "sig") (not (search dir (namestring file)))))))
                   (append (directory (merge-pathnames "*.sig" directory))
                           (directory (merge-pathnames "*.sml" directory))
                           (directory (merge-pathnames "std-*.ML" directory))
))
        #'string< :key #'namestring))

(defun index-sources ()
  (clrhash *structures*) (clrhash *signatures*)
  (mapc #'index-file (source-files (merge-pathnames "shims/" *here*)))
  (index-file (merge-pathnames "src/portableML/poly/w64-SHA1.ML" *hol*))
  (loop for (name . directory) in *variants*
        do (index-file (merge-pathnames (format nil "~A~A.sml" directory name) *hol*)))
  (dolist (directory *directories*)
    (mapc #'index-file (source-files (merge-pathnames (format nil "~A/" directory) *hol*))))
  (mapc #'index-file (source-files (merge-pathnames "generated/" *work*))))

;;; Loading

(defun extended-syntax-p (text)
  "Does TEXT use HOL's extensions of SML's syntax?"
  (or (find #\` text)
      (search (map 'string #'code-char '(#xE2 #x80)) text)
      (search "#(LINE)" text) (search "#(FILE)" text)
      (loop for start = 0 then (1+ end)
            for end = (position #\Newline text :start start)
            while end
            thereis (some (lambda (word)
                            (let ((stop (+ start (length word))))
                              (and (<= stop end) (string= word text :start2 start :end2 stop))))
                          '("Theory " "Theorem " "Definition " "Overload " "Datatype" "Type " "Triviality ")))))

(defun run-sml (program &optional name)
  "Run PROGRAM where HOL is; the value of its variable NAME."
  (load-sml-string program)
  (and name (sml-value name *package-name*)))

(defun load-sml-string (program)
  (uiop:with-temporary-file (:pathname p :type "sml" :stream s :external-format :latin-1)
    (write-string program s)
    :close-stream
    (load-sml-file p :package *package-name*)))

(defun sml-string (string)
  (with-output-to-string (out)
    (write-char #\" out)
    (loop for c across string
          do (when (find c "\"\\") (write-char #\\ out)) (write-char c out))
    (write-char #\" out)))

(defparameter *patches*
  '(;; These take Poly/ML's `int', which is IntInf.int, for granted.
    ("Arbnumcore.sml" ("val zero = 0" "val zero : int = 0") ("val one = 1" "val one : int = 1")
     ("val two = 2" "val two : int = 2"))
    ("Arbintcore.sml" ("val zero = 0" "val zero : int = 0") ("val one = 1" "val one : int = 1")
     ("val two = 2" "val two : int = 2")))
  "Changes to HOL's sources, made as they are loaded: (file (old new)...).")

(defun patched (file)
  (let ((patches (rest (assoc (file-namestring file) *patches* :test #'string=))))
    (if (null patches)
        file
        (let ((text (file-text file))
              (output (merge-pathnames (format nil "patched/~A" (file-namestring file)) *work*)))
          (loop for (old new) in patches
                for at = (or (search old text) (error "~A does not contain ~S" file old))
                do (setf text (concatenate 'string (subseq text 0 at) new (subseq text (+ at (length old))))))
          (ensure-directories-exist output)
          (with-open-file (out output :direction :output :if-exists :supersede :external-format :latin-1)
            (write-string text out))
          output))))

(defun logical-name (file)
  "What HOL calls FILE: HFS_NameMunge keeps theories' files in .hol/objs/."
  (let* ((name (namestring file)) (at (search ".hol/objs/" name)))
    (if at (concatenate 'string (subseq name 0 at) (subseq name (+ at 10))) name)))

(defun translated (file)
  "FILE, or its translation to plain SML."
  (let ((text (file-text file)))
    (if (and (extended-syntax-p text) (gethash :translator *loaded*))
        (let ((output (merge-pathnames (format nil "translated/~A.~A" (base-name file) (pathname-type file)) *work*)))
          (ensure-directories-exist output)
          (run-sml (format nil "val () = let val s = HOLSource.inputFile {quietOpen = true, print = fn s => TextIO.output (TextIO.stdErr, s)} ~A
 val out = TextIO.openOut ~A in TextIO.output (out, s); TextIO.closeOut out end"
                           (sml-string (logical-name file)) (sml-string (namestring output))))
          output)
        file)))

(defvar *backtrace* nil "How many frames to show when a script fails, or nil.")
(defvar *loading* nil "The files being loaded, the innermost first.")
(declaim (ftype function need-in load-file build-theory))
(defun search-any (strings text)
  (some (lambda (string) (search string text)) strings))

(defun load-directories (directories)
  "Load all modules of DIRECTORIES, as HOL's build does before it goes on:
later files declare constructors and infixes at top level."
  (dolist (directory directories)
    (dolist (file (source-files (merge-pathnames (format nil "~A/" directory) *hol*)))
      (load-file file))))

(defvar *mentions* (make-hash-table :test 'equal)
  "File -> the structures and the signatures it needs from other files.")

(defun mentions (file)
  "The structures and the signatures, two lists, that FILE needs from others."
  (let ((key (namestring file)))
    (values-list
     (or (gethash key *mentions*)
         (setf (gethash key *mentions*)
               (let ((tokens (tokens (file-text file))))
                 (multiple-value-bind (structures signatures) (references tokens)
                   (multiple-value-bind (own-structures own-signatures) (definitions tokens)
                     (setf own-structures (union own-structures (local-structures tokens) :test #'string=))
                     (list (reverse (set-difference structures own-structures :test #'string=))
                           (set-difference signatures own-signatures :test #'string=))))))))))

(defvar *plan-only* nil
  "True while NEED only finds out what it would load: nothing is loaded, but
*LOADED* gets the files' names.")

(defun load-file (file)
  "Load FILE after the modules it mentions."
  (let ((key (namestring file)) (*loading* *loading*))
    (when (eq (gethash key *loaded*) :loading)
      (note "~A is needed while it is being loaded, by ~A" (enough-namestring file *hol*)
            *loading*))
    (unless (gethash key *loaded*)
      (setf (gethash key *loaded*) :loading)
      (push (enough-namestring file *hol*) *loading*)
      ;; What files take for granted.
      (need-in *structures* "HOL_First")
      (let ((directory (first (last (pathname-directory file)))))
        (cond ((member directory '("prekernel" "0") :test #'string=) (need-in *structures* "HOL_Init"))
              ((search "/src/" (namestring file))
               (unless (search-any '("/portableML/" "/prekernel/" "/0/" "/thm/") (namestring file))
                 (load-directories '("src/portableML" "src/portableML/monads" "src/portableML/rawtheory"
                                     "src/prekernel" "src/0"))
                 (need-in *structures* "Kernel")))))
      ;; X.sig, then what X.sml mentions.
      (let ((signature (make-pathname :type "sig" :defaults file)))
        (when (and (not (equal (pathname-type file) "sig")) (probe-file signature)) (load-file signature)))
      (multiple-value-bind (structures signatures) (mentions file)
        (dolist (name signatures) (need-in *signatures* name))
        (dolist (name structures) (need-in *structures* name)))
      (unless *plan-only*
        (note "~A" (enough-namestring file *hol*))
        (let ((start (get-internal-real-time)))
          (load-sml-file (translated (patched file)) :package *package-name*)
          (let ((seconds (/ (- (get-internal-real-time) start) internal-time-units-per-second)))
            (when (> seconds 5) (note "  ~,1F s" seconds)))))
      (setf (gethash key *loaded*) :loaded))))

(defun need-in (table name)
  (let ((file (gethash name table)))
    (cond (file (load-file file))
          ((and (eq table *structures*) (script-of name)) (build-theory name)))))

;;; Theories.  fooScript.sml proves the theorems of a theory and writes
;;; fooTheory.sig, .sml and .dat, which other modules load.  As with
;;; Holmake a script runs in a process of its own: here a fork of this one,
;;; after what the script mentions is loaded.

(defun script-of (name)
  "The script that makes the theory NAME, `fooTheory', or nil."
  (when (uiop:string-suffix-p name "Theory")
    (let ((file (format nil "~AScript.sml" (subseq name 0 (- (length name) 6)))))
      (some (lambda (directory) (probe-file (merge-pathnames (format nil "~A/~A" directory file) *hol*)))
            *directories*))))

(defun theory-file (name type)
  ;; where HFS_NameMunge puts them
  (merge-pathnames (format nil "theories/.hol/objs/~A.~A" name type) *work*))

(defun load-references (file)
  (multiple-value-bind (structures signatures) (mentions file)
    (dolist (name signatures) (need-in *signatures* name))
    (dolist (name structures) (need-in *structures* name))))

(defun load-for-script (script)
  "Load what SCRIPT needs to run; the file to run."
  (need-in *structures* "HolKernel")
  (load-references script)
  (need-in *structures* "HOL_Interactive")
  (let ((source (translated (patched script))))
    ;; What HOL's syntax stands for: Definition ... End mentions TotalDefn,
    ;; CoInductive ... End CoIndDefLib.
    (load-references source)
    source))

(defun run-script (script source)
  "Run SCRIPT, translated to SOURCE, for its files, in a fork of this
process; true if it succeeds."
  (note "proving ~A" (enough-namestring script *hol*))
  (let ((directory (ensure-directories-exist (merge-pathnames "theories/" *work*)))
        (start (get-internal-real-time)))
    (finish-output) (finish-output *error-output*)
    (let ((child (sb-posix:fork)))
      (when (zerop child)
        (let ((status 1))
          (unwind-protect
               (handler-case
                   (uiop:with-current-directory (directory)
                     (handler-bind ((error (lambda (condition)
                                             (format t "~&[hol] ~A: ~A~%" (enough-namestring script *hol*) condition)
                                             (when *backtrace* (sb-debug:print-backtrace :count *backtrace*)))))
                       (load-sml-file source :package *package-name*))
                     (setf status 0))
                 (error () nil))
            (finish-output)
            (sb-ext:exit :code status :abort t))))
      (prog1 (zerop (sb-posix:wexitstatus (nth-value 1 (sb-posix:waitpid child 0))))
        (note "  ~,1F s" (/ (- (get-internal-real-time) start) internal-time-units-per-second))))))

(defun theory-made-p (name)
  (probe-file (theory-file name "sml")))

(defvar *planned-theories* nil
  "While *PLAN-ONLY*: the theories needed that are not made, the last first.")

(defun build-theory (name)
  "Make the theory NAME, `fooTheory', unless its files are there, and load it."
  (let* ((script (script-of name)) (key (namestring script)))
    (unless (gethash key *loaded*)
      (setf (gethash key *loaded*) :loading)
      (need-in *structures* "HolKernel")
      (unless (theory-made-p name)
        (let ((source (load-for-script script)))
          (cond (*plan-only* (push name *planned-theories*))
                ((not (run-script script source))
                 (error "~A failed" (enough-namestring script *hol*))))))
      (when (theory-made-p name)
        (dolist (type '("sig" "sml"))
          (load-file (theory-file name type))))
      (setf (gethash key *loaded*) :loaded))))

(defun directory-theories (directory)
  "The theories whose scripts are in DIRECTORY, a directory of HOL's."
  (sort (loop for file in (uiop:directory-files (merge-pathnames directory *hol*) "*Script.sml")
              for name = (pathname-name file)
              collect (concatenate 'string (subseq name 0 (- (length name) (length "Script")))
                                   "Theory"))
        #'string<))

(defun need (&rest names)
  "Load the structures (or functors, or signatures) NAMES and what they need.
A name that ends in `/' stands for the theories of that directory."
  ;; A proof sees every theory loaded before it (srw_ss () has their
  ;; simplifications), so theories are best proved in the order of HOL's
  ;; own build, *DIRECTORIES*.
  (dolist (name (loop for name in names
                      if (uiop:string-suffix-p name "/")
                        append (directory-theories name)
                      else collect name))
    (or (need-in *structures* name) (gethash name *structures*)
        (need-in *signatures* name) (gethash name *signatures*)
        (script-of name)                ; it was loaded before
        (error "No HOL module is called ~A" name))))

;;; Generated sources: HOL's lexers and grammar, made by HOL's own ml-lex
;;; and ml-yacc, run by cl-sml.

(defun generate (tool-files call input result &optional (also nil))
  (let ((copy (merge-pathnames (format nil "generated/~A" (file-namestring (merge-pathnames input *hol*))) *work*))
        (*package-name* "SML.HOL-TOOLS"))
    (ensure-directories-exist copy)
    (unless (probe-file (merge-pathnames (format nil "generated/~A" result) *work*))
      (note "generating ~A" result)
      (uiop:copy-file (merge-pathnames input *hol*) copy)
      (dolist (file tool-files)
        (unless (gethash file *loaded*)
          (setf (gethash file *loaded*) :loaded)
          (load-sml-file (merge-pathnames file *hol*) :package *package-name*)))
      (run-sml (format nil "val () = ~A ~A" call (sml-string (namestring copy))))
      (loop for (from to) in also
            do (uiop:rename-file-overwriting-target
                (merge-pathnames (format nil "generated/~A" from) *work*)
                (merge-pathnames (format nil "generated/~A" to) *work*))))))

(defun generate-sources ()
  (generate '("tools/mllex/mllex.sml") "LexGen.lexGen" "tools/parsing/HolLex" "HolLex.sml")
  (generate '("tools/mllex/mllex.sml") "LexGen.lexGen" "src/parse/base_lexer" "base_lexer.sml")
  (generate '("tools/mllex/mllex.sml") "LexGen.lexGen" "src/portableML/HOLsexp.lex" "HOLsexp.lex.sml")
  (generate '("tools/mllex/mllex.sml") "LexGen.lexGen" "tools/mlyacc/src/yacc.lex" "yacc.lex.sml")
  (generate (append (loop for file in '("base-sig" "join" "lrtable" "stream" "parser2")
                          collect (format nil "tools/mlyacc/mlyacclib/MLY_~A.sml" file))
                    (loop for file in '("utils-sig" "utils" "sigs" "verbose" "hdr" "yacc-grm-sig" "yacc-grm"
                                        "yacc.lex" "parse" "core" "coreutils" "graph" "look" "lalr"
                                        "mklrtable" "grammar" "mkprstruct" "shrink" "absyn-sig" "yacc"
                                        "absyn" "link")
                          collect (if (string= file "yacc.lex")
                                      (namestring (merge-pathnames "generated/yacc.lex.sml" *work*))
                                      (format nil "tools/mlyacc/src/~A.sml" file))))
            "ParseGen.parseGen" "src/portableML/HOLsexp.grm" "HOLsexp.grm.sml"
            '(("HOLsexp.grm.sig" "HOLsexp.grm-sig.sml"))))

(defun load-hol (&optional (names '("bossLib")))
  "Load HOL up to its modules NAMES, making the theories they need.  Theories
made before (in .cache/hol/theories/) are loaded, not proved again."
  (sb-posix:setenv "HOLDIR" (string-right-trim "/" (namestring *hol*)) 1)
  (generate-sources)
  (index-sources)
  (unless (gethash :translator *loaded*)
    (need "HOLSource")
    (setf (gethash :translator *loaded*) t))
  ;; Parse, before the modules whose names HOL's build knows from
  ;; elsewhere mention it.
  (need "Parse" "boolpp" "TexTokenMap" "GrammarSpecials" "boolLib")
  (apply #'need names))

;;; Proving theories apart.  A proof sees every theory that its process has
;;; loaded: srw_ss () has their simplifications and the parser their
;;; constants.  Holmake proves each theory in a process that has loaded what
;;; its script mentions and no more, and HOL's scripts count on that.  To load
;;; so much anew for each would take hours.  Instead, processes that have
;;; loaded what one script needs wait to be forked for others that need all
;;; of it and more.

(defun copy-table (table)
  (let ((copy (make-hash-table :test (hash-table-test table) :size (hash-table-count table))))
    (maphash (lambda (key value) (setf (gethash key copy) value)) table)
    copy))

(defmacro planning (&body body)
  "The files that would be loaded after BODY, a table."
  `(let ((*loaded* (copy-table *loaded*)) (*plan-only* t))
     ,@body
     *loaded*))

(defun theories-to-make (names)
  "The theories not made yet that the modules NAMES need, in an order in
which they can be made."
  (let ((*planned-theories* nil))
    (planning (apply #'need names))
    (reverse *planned-theories*)))

(defstruct process id loaded in out)

(defun fifo (id direction)
  (namestring (merge-pathnames (format nil "processes/~D.~A" id direction) *work*)))

(defun fork-process (from id)
  "Have FROM, a process or NIL for this one, fork the process ID."
  (dolist (direction '("in" "out"))
    (let ((name (fifo id direction)))
      (ensure-directories-exist name)
      (when (probe-file name) (delete-file name))
      (sb-posix:mkfifo name #o600)))
  (if from
      (tell from "~D" id)
      (progn (finish-output)
             (when (zerop (sb-posix:fork)) (serve id))))
  (make-process :id id
                :in (open (fifo id "in") :direction :output :if-exists :append)
                :out (open (fifo id "out"))))

(defun tell (process control &rest arguments)
  "Send PROCESS a line, which one that has died does not get."
  (handler-case (progn (format (process-in process) "~?~%" control arguments)
                       (finish-output (process-in process)))
    (stream-error () nil)))

(defun serve (id)
  "The process ID: do what the lines of its fifo say.  A number is the
process to fork; (need NAME) loads the module; (load NAME) loads what the
theory's script needs; (prove NAME) runs it; they answer T or NIL, and
(alive NAME) T."
  (with-open-file (in (fifo id "in"))
    (with-open-file (out (fifo id "out") :direction :output :if-exists :append)
      (loop
        (let ((command (let ((*package* (find-package '#:cl-sml-hol))) (read in nil '(quit)))))
          ;; Those it forked and that have ended.
          (ignore-errors (loop until (eql 0 (sb-posix:waitpid -1 sb-posix:wnohang))))
          (if (integerp command)
              (progn (finish-output)
                     (when (zerop (sb-posix:fork)) (serve command)))
              (destructuring-bind (operation &optional name) command
                (when (eq operation 'quit)
                  (sb-ext:exit :code 0 :abort t))
                (print (handler-case
                           (ecase operation
                             (alive t)
                             (need (need name) t)
                             (load (load-for-script (script-of name)) t)
                             (prove (let ((script (script-of name)))
                                      (run-script script (translated (patched script))))))
                         (error (condition)
                           (note "~A: ~A" name condition)
                           nil))
                       out)
                (finish-output out))))))))

(defun subtable-p (a b)
  (and (<= (hash-table-count a) (hash-table-count b))
       (loop for key being the hash-keys of a always (nth-value 1 (gethash key b)))))

(defun ask (process operation name)
  "What PROCESS answers, or NIL when it has died."
  (tell process "(~A ~S)" operation name)
  (let ((answer (read (process-out process) nil :died)))
    (cond ((eq answer :died)
           (note "process ~D died (of too little memory, or of a stack too small)"
                 (process-id process))
           nil)
          (t answer))))

(defparameter *stages* '("numLib" "pred_setLib" "listLib" "bossLib" "intLib" "wordsLib" "realLib")
  "Modules that many scripts need: a process that has loaded one of them and
what it needs is kept.")

(defun make-theories (names &key (processes 4))
  "Make the theories that the modules NAMES need, each in a process that has
loaded what its script mentions and no more; the theories that could not be
made.  Up to PROCESSES processes, and one for each of *STAGES*, wait to be
forked."
  (index-sources)
  (let* ((id 0)
         (first (let ((process (fork-process nil 0)))
                  (setf (process-loaded process) (copy-table *loaded*))
                  process))
         (stages (loop for name in *stages* collect (cons name nil)))
         (waiting nil) (failed nil))
    (labels ((plan (function name)
               ;; What would be loaded, and the theories that are missing.
               (let* ((*planned-theories* nil)
                      (loaded (planning (funcall function name))))
                 (values loaded *planned-theories*)))
             (best (loaded)
               (let ((best (candidate loaded)))
                 (loop until (or (eq best first) (ask best "alive" ""))
                       do (forget best)
                          (setf best (candidate loaded)))
                 best))
             (forget (process)
               (setf waiting (remove process waiting))
               (dolist (stage stages)
                 (when (eq (cdr stage) process) (setf (cdr stage) nil))))
             (candidate (loaded)
               (let ((best first))
                 (dolist (process (append waiting (remove nil (mapcar #'cdr stages))) best)
                   (when (and (subtable-p (process-loaded process) loaded)
                              (> (hash-table-count (process-loaded process))
                                 (hash-table-count (process-loaded best))))
                     (setf best process)))))
             (start (loaded name operation)
               ;; A new process that has loaded LOADED, or NIL.
               (let* ((from (best loaded))
                      (process (fork-process from (incf id))))
                 (setf (process-loaded process) loaded)
                 (note "~A: ~D files, ~D of them from process ~D" name (hash-table-count loaded)
                       (hash-table-count (process-loaded from)) (process-id from))
                 ;; The one used last comes first.
                 (when (member from waiting)
                   (setf waiting (cons from (remove from waiting))))
                 (cond ((ask process operation name) process)
                       (t (end process) nil))))
             (end (process)
               (tell process "(quit)")
               (ignore-errors (close (process-in process) :abort t))
               (close (process-out process))))
      (dolist (name (theories-to-make names))
        (multiple-value-bind (loaded missing)
            (plan (lambda (name) (load-for-script (script-of name))) name)
          (cond (missing
                 (note "~A needs ~{~A~^, ~}, which failed" name missing)
                 (push name failed))
                (t
                 (dolist (stage stages)
                   (unless (cdr stage)
                     (multiple-value-bind (stage-loaded missing) (plan #'need (car stage))
                       (when (and (null missing) (subtable-p stage-loaded loaded))
                         (setf (cdr stage) (start stage-loaded (car stage) "need"))))))
                 (let ((process (start loaded name "load")))
                   (unless (and process (ask process "prove" name) (theory-made-p name))
                     (note "FAILED ~A" name)
                     (push name failed))
                   (when process (push process waiting)))
                 (when (> (length waiting) processes)
                   (end (first (last waiting)))
                   (setf waiting (butlast waiting)))))))
      (mapc #'end (cons first (append waiting (remove nil (mapcar #'cdr stages))))))
    (reverse failed)))
