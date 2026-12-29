(in-package #:cl-sml)

;;; Programs of many files: the MLB files of MLton and the ML Kit ("ML
;;; Basis" files) and the CM files of SML/NJ (its Compilation Manager).
;;;
;;; SML-PROJECT-ITEMS lists what such a file stands for in the order to load
;;; it, and LOAD-SML-PROJECT loads that into one SML package.  What a
;;; library hides (`local' in an MLB file, a CM library's export list) is
;;; visible here all the same; since a later binding does not change what
;;; earlier files refer to, that only matters where a file means a name of
;;; the Basis that a library hides behind one of its own.

(defvar *sml-path-variables* nil
  "Values for $(NAME) in an MLB file and for the anchors $NAME of a CM file:
an alist of names and directories.  A name that is not here is looked up in
the environment.")

(defvar *sml-library-files*
  '(("basis/" . :basis) ("basis.cm" . :basis) ("basis.mlb" . :basis)
    ;; BackTrace is among *SML-COMPATIBILITY-FILES*.
    ("smlnj-tdp/back-trace.cm" . :basis)
    ("mlyacc-lib/mlyacc-lib.mlb" . :ml-yacc-lib) ("ml-yacc-lib.cm" . :ml-yacc-lib)
    ("ml-yacc/ml-yacc-lib.cm" . :ml-yacc-lib))
  "The libraries of a compiler that MLB files name as $(SML_LIB)/NAME and CM
files as $/NAME: an alist of the names, or their beginnings with a `/' at
the end, and :basis for the Basis Library, :ml-yacc-lib, or the path of an
MLB, CM or SML file to load for them.")

(defvar *sml-nj-library-directory* nil
  "The directory of the SML/NJ Library's sources (Util/, PP/, ...), for the
project files that name $/smlnj-lib.cm or $(SML_LIB)/smlnj-lib/..., or NIL for the
path variable SMLNJ_LIB's value.  It is not part of cl-sml.")

(defvar *sml-cm-symbols*
  '(("SMLNJ_VERSION" . 110) ("SMLNJ_MINOR_VERSION" . 99) ("SIZE_64" . 1) ("LARGEWORD_64" . 1)
    ("ARCH_AMD64" . 1) ("OPSYS_UNIX" . 1))
  "The symbols defined for the #if lines of CM files, and their values.")

(defvar *sml-ml-lex-directory* nil
  "Where the sources of ml-lex and ml-yacc are, as HOL4 has them (mllex/ and
mlyacc/), or NIL for the submodule HOL/.")

(defvar *sml-generated-directory* nil
  "Where the files that ml-lex and ml-yacc make go, or NIL for a directory
of the user's cache.")

(defun sml-project-error (file format-control &rest arguments)
  (error "~A: ~?" file format-control arguments))

;;; Words.  In both kinds of file they are separated by blanks, and comments
;;; are SML's.

(defun sml-project-words (text separators)
  "The words of TEXT: strings, (:quoted STRING) for those in double quotes,
and each of the characters SEPARATORS on its own."
  (let ((words nil) (start nil) (i 0) (n (length text)))
    (flet ((end-word ()
             (when start
               (push (subseq text start i) words)
               (setf start nil))))
      (loop while (< i n)
            do (let ((c (char text i)))
                 (cond
                   ((and (char= c #\() (< (1+ i) n) (char= (char text (1+ i)) #\*))
                    (end-word)
                    (let ((depth 0))
                      (loop
                        (when (>= i n) (return))
                        (cond ((eql (mismatch "(*" text :start2 i) 2) (incf depth) (incf i 2))
                              ((eql (mismatch "*)" text :start2 i) 2) (decf depth) (incf i 2)
                               (when (zerop depth) (return)))
                              ((and (= (+ i 2) n)
                                    (string= "*)" text :start2 i))
                               (decf depth) (incf i 2) (return))
                              (t (incf i))))))
                   ((char= c #\")
                    (end-word)
                    (let ((end (or (position #\" text :start (1+ i)) n)))
                      (push (list :quoted (subseq text (1+ i) end)) words)
                      (setf i (min n (1+ end)))))
                   ((member c '(#\Space #\Tab #\Newline #\Return #\Page))
                    (end-word) (incf i))
                   ;; a path may have $(NAME) in it
                   ((and (char= c #\$) (< (1+ i) n) (char= (char text (1+ i)) #\())
                    (unless start (setf start i))
                    (setf i (min n (1+ (or (position #\) text :start i) n)))))
                   ((find c separators)
                    (end-word) (push (string c) words) (incf i))
                   (t (unless start (setf start i)) (incf i)))))
      (end-word))
    (nreverse words)))

(defun sml-project-path-word (word)
  (if (consp word) (second word) word))

(defun sml-path-variable-value (name)
  (or (cdr (assoc name *sml-path-variables* :test #'string=))
      (uiop:getenvp name)))

(defun sml-path-variable (name file)
  (or (sml-path-variable-value name)
      (sml-project-error file "~A has no value: see *SML-PATH-VARIABLES*" name)))

(defun sml-library-file (name)
  "The file or keyword for the library file NAME of a compiler, or NIL."
  (or (cdr (find-if (lambda (entry)
                      (let ((known (car entry)))
                        (if (uiop:string-suffix-p known "/")
                            (uiop:string-prefix-p known name)
                            (string= known name))))
                    *sml-library-files*))
      (let ((directory (or *sml-nj-library-directory* (sml-path-variable-value "SMLNJ_LIB"))))
        (and directory
             (sml-nj-library-file name (uiop:ensure-directory-pathname directory))))))

(defun sml-nj-library-file (name directory)
  "The file for NAME, $/NAME in a CM file or $(SML_LIB)/NAME in an MLB file,
among the SML/NJ Library's in DIRECTORY, or NIL."
  (if (uiop:string-prefix-p "smlnj-lib/" name)
      (let ((path (merge-pathnames (uiop:parse-native-namestring (subseq name 10)) directory)))
        (or (probe-file path)
            ;; Without MLton's additions there are only the CM files.
            (and (equal (pathname-type path) "mlb")
                 (probe-file (make-pathname :type "cm" :defaults path)))))
      (and (uiop:string-suffix-p name ".cm")
           (some (lambda (subdirectory)
                   (probe-file (merge-pathnames (uiop:parse-native-namestring name) subdirectory)))
                 (uiop:subdirectories directory)))))

(defun sml-project-member (path file)
  "What PATH means in the project file FILE: a pathname, or a keyword for a
library that is not a file."
  (when (uiop:string-prefix-p "$(MLTON_ROOT)/" path)
    (setf path (concatenate 'string "$(SML_LIB)/" (subseq path 14))))
  (flet ((library (name)
           (or (sml-library-file name)
               (sml-project-error file "no library ~A: see *SML-LIBRARY-FILES*" name)))
         (slashed (directory)
           (if (uiop:string-suffix-p directory "/") directory (format nil "~A/" directory))))
    (cond
      ((uiop:string-prefix-p "$(SML_LIB)/" path)
       (if (or (sml-library-file (subseq path 11))
               (not (sml-path-variable-value "SML_LIB")))
           (library (subseq path 11))
           (merge-pathnames (uiop:parse-native-namestring (subseq path 11))
                            (slashed (sml-path-variable "SML_LIB" file)))))
      ((uiop:string-prefix-p "$/" path) (library (subseq path 2)))
      (t
       (let ((text path))
         ;; $(NAME) anywhere, and CM's $NAME at the start.
         (loop for start = (search "$(" text)
               while start
               do (let ((end (or (position #\) text :start start)
                                 (sml-project-error file "~A is not a path" path))))
                    (setf text (concatenate 'string (subseq text 0 start)
                                            (sml-path-variable (subseq text (+ start 2) end) file)
                                            (subseq text (1+ end))))))
         (when (uiop:string-prefix-p "$" text)
           (let* ((slash (or (position #\/ text) (length text)))
                  (name (subseq text 1 slash)))
             (cond
               ((and (string= name "smlnj") (< slash (length text)))
                (return-from sml-project-member (library (subseq text (1+ slash)))))
               ;; $smlnj-tdp/back-trace.cm
               ((and (uiop:string-prefix-p "smlnj" name)
                     (not (sml-path-variable-value name)))
                (return-from sml-project-member (library (subseq text 1))))
               (t
                 (setf text (concatenate 'string
                                         (string-right-trim "/" (sml-path-variable name file))
                                         (subseq text slash)))))))
         (merge-pathnames (uiop:parse-native-namestring text)
                          (uiop:pathname-directory-pathname file)))))))

;;; ml-lex and ml-yacc

(defun sml-ml-lex-directory ()
  (or *sml-ml-lex-directory*
      (let ((directory (asdf:system-relative-pathname "cl-sml" "HOL/tools/")))
        (and (probe-file (merge-pathnames "mllex/mllex.sml" directory)) directory))
      (error "ml-lex and ml-yacc are not here: get the submodule HOL/, or set ~
              CL-SML:*SML-ML-LEX-DIRECTORY*")))

(defparameter *sml-generator-package-name* "SML.ML-LEX-YACC")

(defun sml-ml-yacc-lib-files ()
  (mapcar (lambda (name)
            (merge-pathnames (format nil "mlyacc/mlyacclib/MLY_~A.sml" name)
                             (sml-ml-lex-directory)))
          '("base-sig" "join" "lrtable" "stream" "parser2")))

(defvar *sml-generators-loaded* nil)

(defun sml-run-generator (which call input)
  "Apply the SML function CALL of the generator WHICH, :lex or :yacc, to the
path INPUT."
  (let ((package *sml-generator-package-name*)
        (directory (sml-ml-lex-directory)))
    (flet ((ensure (which files)
             (unless (member which *sml-generators-loaded*)
               (handler-bind ((sml-match-warning #'muffle-warning))
                 (dolist (file files) (load-sml-file file :package package)))
               (push which *sml-generators-loaded*)))
           (call (call input)
             (let ((*standard-output* (make-broadcast-stream)))
               (funcall (sml-value call package) (sml-encode-string (uiop:native-namestring input))))))
      (ensure :lex (list (merge-pathnames "mllex/mllex.sml" directory)))
      (when (eq which :yacc)
        ;; ml-yacc's own lexer is made by ml-lex.
        (unless (member :yacc *sml-generators-loaded*)
          (let ((lexer (merge-pathnames "yacc.lex" (sml-generated-directory directory))))
            (ensure-directories-exist lexer)
            (uiop:copy-file (merge-pathnames "mlyacc/src/yacc.lex" directory) lexer)
            (call "LexGen.lexGen" lexer)
            (ensure :yacc
                    (append (sml-ml-yacc-lib-files)
                            (loop for name in '("utils-sig" "utils" "sigs" "verbose" "hdr"
                                                "yacc-grm-sig" "yacc-grm" :lexer "parse" "core"
                                                "coreutils" "graph" "look" "lalr" "mklrtable"
                                                "grammar" "mkprstruct" "shrink" "absyn-sig"
                                                "yacc" "absyn" "link")
                                  collect (if (eq name :lexer)
                                              (merge-pathnames "yacc.lex.sml" lexer)
                                              (merge-pathnames
                                               (format nil "mlyacc/src/~A.sml" name)
                                               directory))))))))
      (call call input))))

(defun sml-generated-directory (source-directory)
  "Where files made from those of SOURCE-DIRECTORY go."
  (let ((name (string-left-trim "/" (uiop:native-namestring source-directory))))
    (uiop:parse-native-namestring
     (format nil "~A~A" (uiop:native-namestring
                         (or *sml-generated-directory* (uiop:xdg-cache-home "cl-sml" "generated/")))
             name))))

(defun sml-generated-files (source)
  "Make and return the SML files of SOURCE, input of ml-lex or ml-yacc."
  (let* ((lexp (string/= (pathname-type source) "grm" ))
         (lexp (and lexp (string/= (pathname-type source) "y")))
         (directory (sml-generated-directory (uiop:pathname-directory-pathname source)))
         (copy (merge-pathnames (file-namestring source) directory))
         (results (mapcar (lambda (type)
                            (uiop:parse-native-namestring
                             (format nil "~A.~A" (uiop:native-namestring copy) type)))
                          (if lexp '("sml") '("sig" "sml")))))
    (unless (and (every #'probe-file results)
                 (>= (file-write-date (first results)) (file-write-date source)))
      (ensure-directories-exist copy)
      (uiop:copy-file source copy)
      (sml-run-generator (if lexp :lex :yacc) (if lexp "LexGen.lexGen" "ParseGen.parseGen") copy))
    results))

(defun sml-source-or-generated (path file)
  "PATH, or if there is no such file the one that ml-lex or ml-yacc makes."
  (if (probe-file path)
      path
      (let* ((name (uiop:native-namestring path))
             (source (and (find (pathname-type path) '("sml" "sig") :test #'equal)
                          (uiop:parse-native-namestring
                           (subseq name 0 (position #\. name :from-end t))))))
        (if (and source (find (pathname-type source) '("lex" "grm") :test #'equal)
                 (probe-file source))
            (find (pathname-type path) (sml-generated-files source)
                  :key #'pathname-type :test #'string=)
            (sml-project-error file "there is no file ~A" name)))))

;;; Items.  (:file PATHNAME) or (:program TEXT); each file once.

(defvar *sml-project-seen*)

(defvar *sml-scanned-items*)

(defun sml-project-items (file)
  "What the MLB, CM or SML file FILE stands for, in the order to load it:
(:file PATHNAME) or (:program SML-TEXT)."
  (let ((*sml-project-seen* (make-hash-table :test #'equal))
        (*sml-scanned-items* (make-hash-table :test #'equal)))
    (sml-add-compatibility-files (sml-project-file-items (merge-pathnames file) file))))

(defparameter *sml-compatibility-files*
  '(("SMLofNJ" "SMLofNJ") ("Signals" "SMLofNJ" "Signals") ("Unsafe" "Unsafe") ("MLton" "MLton")
    ("Posix" "Posix") ("Unix" "Posix" "Unix") ("Socket" "Socket") ("BackTrace" "BackTrace")
    ("CharBuffer" "MonoBuffer") ("Word8Buffer" "MonoBuffer") ("MONO_BUFFER" "MonoBuffer")
    ("Word8VectorSlice.getVec" "MonoSequence") ("CharVectorSlice.getVec" "MonoSequence"))
  "The modules (and values of modules) that SML/NJ and MLton have besides the
Basis Library's, and the files of src/compat/ that define some of them.")

(defun sml-add-compatibility-files (items)
  "ITEMS after the files of *SML-COMPATIBILITY-FILES* for the modules that
they mention before they define them."
  (let ((missing (mapcar #'first *sml-compatibility-files*)) (needed nil))
    (loop for (kind value) in items
          do (destructuring-bind (defined mentioned long-names)
                 (sml-item-modules (list kind value))
               (dolist (name missing)
                 (when (if (find #\. name)
                           (find name long-names :test #'string=)
                           (find name mentioned :key #'cdr :test #'string=))
                   (dolist (file (rest (assoc name *sml-compatibility-files* :test #'string=)))
                     (pushnew file needed :test #'string=))
                   (setf missing (remove name missing)))
                 (when (find name defined :key #'cdr :test #'string=)
                   (setf missing (remove name missing))))))
    (append (loop for name in (nreverse needed)
                  collect (list :file (asdf:system-relative-pathname
                                       "cl-sml" (format nil "src/compat/~A.sml" name))))
            items)))

(defun sml-project-file-items (path file)
  (if (keywordp path)
      (ecase path
        (:basis nil)
        (:ml-yacc-lib (mapcan (lambda (path) (sml-project-file-items path file))
                              (sml-ml-yacc-lib-files))))
      (let ((type (pathname-type path)))
        (if (member type '("lex" "l" "grm" "y") :test #'equal)
            (mapcan (lambda (path) (sml-project-file-items path file)) (sml-generated-files path))
            (let* ((path (truename (sml-source-or-generated path file)))
                   (key (namestring path)))
              (unless (gethash key *sml-project-seen*)
                (setf (gethash key *sml-project-seen*) t)
                (cond ((equal type "mlb") (sml-mlb-items path))
                      ((equal type "cm") (sml-cm-items path))
                      (t (list (list :file path))))))))))

;;; MLB files.  A basis binds modules (and bases); what a program loaded here
;;; binds, on the other hand, is there from then on, whatever the bases say.
;;; So each file is kept with the basis it is elaborated in, and where a name
;;; means another module to a file than the last one of that name,
;;; SML-SCOPED-ITEMS puts a `structure A = B' before the file.  Only modules
;;; are treated so, not the values, types and fixities of the top level.
;;;
;;; A basis is an alist, the newest binding first, from (KIND . NAME) to a
;;; module's identity, (ENTRY KIND . NAME) for the entry that binds it or
;;; (:INITIAL KIND . NAME) for the Basis Library's, and from (:BASIS . NAME)
;;; to another basis.

(defun sml-item-modules (item)
  "The modules that ITEM, a (:file PATHNAME) or (:program TEXT), defines and
those it mentions (see SML-TOKEN-MODULES), and the long names in it."
  (destructuring-bind (kind value) item
    (let ((key (if (eq kind :file) (namestring value) value)))
      (or (gethash key *sml-scanned-items*)
          (setf (gethash key *sml-scanned-items*)
                (multiple-value-bind (defined mentioned uncertain tokens)
                    (if (eq kind :file)
                        (sml-file-modules value)
                        (sml-token-modules (coerce (lex-sml value) 'list)))
                  (declare (ignore uncertain))
                  (list defined mentioned
                        (loop for token in tokens
                              when (eq (sml-token-kind token) :long)
                                collect (sml-token-value token)))))))))

(defstruct (sml-mlb-entry (:conc-name mlb-entry-) (:constructor make-sml-mlb-entry (item basis)))
  item
  ;; What ITEM is elaborated in, or :ANY for the files of a CM description.
  basis)

(defun sml-initial-module-p (key)
  "Does the Basis Library bind the module KEY, (KIND . NAME)?"
  (let ((env (cl-sml.types::initial-env)))
    (assoc (cdr key)
           (ecase (car key)
             (:structure (cl-sml.types::env-se env))
             (:signature (cl-sml.types::env-g env))
             (:functor (cl-sml.types::env-f env)))
           :test #'string=)))

(defun sml-module-identity (key basis)
  "What KEY means in BASIS, or NIL when nothing says."
  (or (cdr (assoc key basis :test #'equal))
      (and (sml-initial-module-p key) (cons :initial key))))

(defun same-sml-module-p (identity1 identity2)
  (and (eq (car identity1) (car identity2)) (equal (cdr identity1) (cdr identity2))))

(defun sml-mlb-items (file)
  (multiple-value-bind (entries basis) (sml-mlb-entries file (make-hash-table :test #'equal))
    (sml-scoped-items entries basis)))

(defun sml-scoped-items (entries basis)
  "The items of ENTRIES, between them what gives each name the meaning it has
in the basis of the entry that comes next, and in BASIS at the end."
  (let ((bound (make-hash-table :test #'equal)) ; what the names mean by now
        (before nil)                            ; ((ENTRY (KEY . OTHER-NAME) ...) ...)
        (saved nil))                            ; identity -> the name that keeps it
    (labels ((means-p (key identity)
               (same-sml-module-p identity (or (gethash key bound) (cons :initial key))))
             (name-of (identity)
               ;; Its own name, or one that keeps it.
               (cond ((means-p (cdr identity) identity) (cddr identity))
                     ((cdr (assoc identity saved :test #'same-sml-module-p)))
                     (t (let ((name (format nil "Kept~D'~A" (length saved) (cddr identity))))
                          (push (cons identity name) saved)
                          name))))
             (need (keys basis entry)
             (let ((changes nil))
               (dolist (key keys)
                 (let ((identity (sml-module-identity key basis)))
                   (when (and identity (not (means-p key identity)))
                     (push (cons key (name-of identity)) changes)
                     (setf (gethash key bound) identity))))
               (when changes (push (cons entry changes) before)))))
      (dolist (entry entries)
        (destructuring-bind (defined mentioned long-names)
            (sml-item-modules (mlb-entry-item entry))
          (declare (ignore long-names))
          (unless (eq (mlb-entry-basis entry) :any)
            (need mentioned (mlb-entry-basis entry) entry))
          (dolist (key defined)
            (setf (gethash key bound) (cons entry key)))))
      (need (loop for (key . identity) in basis
                  unless (or (eq (car key) :basis) (not (gethash key bound)))
                    collect key)
            basis :end))
    (labels ((program (kind name other)
               (list :program (format nil "~(~A~) ~A = ~A" kind name other)))
             (keep (entry)
               ;; The modules of ENTRY that are needed again, by another name.
               (loop for ((from kind . name) . other) in (reverse saved)
                     when (eq from entry) collect (program kind other name)))
             (change (entry)
               (loop for ((kind . name) . other) in (reverse (rest (assoc entry before)))
                     collect (program kind name other))))
      (append (keep :initial)
              (loop for entry in entries
                    append (change entry)
                    collect (mlb-entry-item entry)
                    append (keep entry))
              (change :end)))))

(defun sml-mlb-entries (file bases)
  "The entries of the MLB file FILE and the basis it stands for.  BASES maps
the files read so far to theirs."
  (let ((words (sml-project-words (uiop:read-file-string file) ";=")))
    ;; The functions for the syntax return the entries and what is bound by
    ;; the phrase they read, in the basis they are given.
    (labels ((next () (pop words))
             (reserved-p (word names) (and (stringp word) (member word names :test #'string=)))
             (expect (name)
               (let ((word (next)))
                 (unless (equal word name)
                   (sml-project-error file "~A expected, not ~A" name
                                      (sml-project-path-word word)))))
             (declarations (basis &rest ends)
               (let ((entries nil) (bound nil))
                 (loop until (or (null words) (reserved-p (first words) ends))
                       do (multiple-value-bind (more new) (declaration (append bound basis))
                            (setf entries (append entries more)
                                  bound (append new bound))))
                 (values entries bound)))
             (scoped (basis function)
               ;; DEC in FUNCTION end
               (multiple-value-bind (entries bound) (declarations basis "in")
                 (expect "in")
                 (multiple-value-bind (more new) (funcall function (append bound basis))
                   (expect "end")
                   (values (append entries more) new))))
             (basis-named (name basis)
               (cdr (assoc (cons :basis name) basis :test #'equal)))
             (expression (basis)
               (let ((word (next)))
                 (cond ((equal word "bas")
                        (multiple-value-prog1 (declarations basis "end") (expect "end")))
                       ((equal word "let") (scoped basis #'expression))
                       (t (values nil (basis-named word basis))))))
             (bindings (binding)
               (let ((entries nil) (bound nil))
                 (loop (multiple-value-bind (more new) (funcall binding)
                         (setf entries (append entries more)
                               bound (append new bound)))
                       (unless (equal (first words) "and") (return))
                       (next))
                 (values entries bound)))
             (declaration (basis)
               (let ((word (next)))
                 (cond
                   ((equal word ";") nil)
                   ((equal word "local")
                    (scoped basis (lambda (basis) (declarations basis "end"))))
                   ((equal word "basis")
                    (bindings (lambda ()
                                (let ((name (next)))
                                  (expect "=")
                                  (multiple-value-bind (entries bound) (expression basis)
                                    (values entries (list (cons (cons :basis name) bound))))))))
                   ((equal word "ann")
                    (loop while (consp (first words)) do (next))
                    (expect "in")
                    (multiple-value-prog1 (declarations basis "end") (expect "end")))
                   ((equal word "open")
                    (values nil
                            (loop with bound = nil
                                  while (and (stringp (first words))
                                             (every #'sml-alnum-char-p (first words))
                                             (not (reserved-p
                                                   (first words)
                                                   '("local" "basis" "ann" "open" "structure"
                                                     "signature" "functor" "in" "end" "and"))))
                                  do (setf bound (append (basis-named (next) basis) bound))
                                  finally (return bound))))
                   ((reserved-p word '("structure" "signature" "functor"))
                    (let ((kind (intern (string-upcase word) '#:keyword)))
                      (bindings (lambda ()
                                  (let* ((name (next))
                                         (other (cond ((equal (first words) "=") (next) (next))
                                                      (t name)))
                                         (identity (sml-module-identity (cons kind other) basis)))
                                    (values nil
                                            (and identity
                                                 (list (cons (cons kind name) identity)))))))))
                   (t (member-file (sml-project-member (sml-project-path-word word) file)
                                   basis)))))
             (member-file (path basis)
               (let ((key (if (keywordp path) path (namestring path))))
                 (multiple-value-bind (known presentp) (gethash key bases)
                   (if presentp
                       (values nil known)
                       (multiple-value-bind (entries bound) (read-member path basis)
                         (setf (gethash key bases) bound)
                         (values entries bound))))))
             (read-member (path basis)
               (if (and (pathnamep path) (equal (pathname-type path) "mlb"))
                   (sml-mlb-entries (truename path) bases)
                   (let ((cmp (or (keywordp path) (equal (pathname-type path) "cm")))
                         (entries nil) (bound nil))
                     (dolist (item (sml-project-file-items path file))
                       (let ((entry (make-sml-mlb-entry
                                     item (if cmp :any (append bound basis)))))
                         (push entry entries)
                         (dolist (key (first (sml-item-modules item)))
                           (push (list* key entry key) bound))))
                     (values (nreverse entries) bound)))))
      (multiple-value-prog1 (declarations nil)
        (when words
          (sml-project-error file "unexpected ~A" (sml-project-path-word (first words))))))))

;;; CM files.  A description lists its files in any order: they are sorted so
;;; that a file comes after those that define the modules it mentions.

(defun sml-cm-lines (text file)
  "TEXT without the lines that its #if lines leave out."
  (let ((states nil))                   ; :on, :off (yet), :done
    (flet ((active-p () (every (lambda (state) (eq state :on)) states)))
      (with-output-to-string (out)
        (with-input-from-string (in text)
          (loop for line = (read-line in nil)
                while line
                do (let* ((trimmed (string-left-trim '(#\Space #\Tab) line))
                          (end (position-if-not #'alpha-char-p trimmed :start (min 1 (length trimmed))))
                          (directive (and (uiop:string-prefix-p "#" trimmed) (subseq trimmed 0 end)))
                          (rest (and directive end (subseq trimmed end))))
                     (flet ((test () (if (sml-cm-condition (or rest "") file) :on :off)))
                       (cond
                         ((null directive) (when (active-p) (write-line line out)))
                         ((string= directive "#if") (push (test) states))
                         ((string= directive "#elif")
                          (setf (first states)
                                (if (eq (first states) :off) (test) :done)))
                         ((string= directive "#else")
                          (setf (first states) (if (eq (first states) :off) :on :done)))
                         ((string= directive "#endif") (pop states))
                         ((and (string= directive "#error") (active-p))
                          (sml-project-error file "~A" (string-trim " " (or rest ""))))))))))))) 

(defun sml-cm-condition (text file)
  "The value of the condition TEXT of an #if line: numbers, symbols and
defined(SYMBOL) with SML's operators."
  (let ((tokens (loop with i = 0
                      while (< i (length text))
                      for c = (char text i)
                      for end = (cond ((alphanumericp c)
                                       (or (position-if-not (lambda (c) (or (alphanumericp c) (char= c #\_)))
                                                            text :start i)
                                           (length text)))
                                      ((find c "<>=~") (or (position-if-not (lambda (c) (find c "<>=")) text :start (1+ i))
                                                           (length text)))
                                      (t (1+ i)))
                      unless (find c '(#\Space #\Tab #\Return))
                        collect (subseq text i end)
                      do (setf i end))))
    (labels ((symbol-value-of (name)
               (cdr (assoc name *sml-cm-symbols* :test #'string=)))
             (primary ()
               (let ((token (pop tokens)))
                 (cond
                   ((null token) (sml-project-error file "bad condition ~A" text))
                   ((string= token "(") (prog1 (expression 0) (pop tokens)))
                   ((string= token "not") (if (true-p (primary)) 0 1))
                   ((string= token "~") (- (primary)))
                   ((string= token "defined")
                    (pop tokens)
                    (prog1 (if (symbol-value-of (pop tokens)) 1 0) (pop tokens)))
                   ((digit-char-p (char token 0)) (parse-integer token))
                   (t (or (symbol-value-of token) 0)))))
             (true-p (value) (not (eql value 0)))
             (precedence (token)
               (cdr (assoc token '(("orelse" . 1) ("andalso" . 2) ("=" . 3) ("<>" . 3) ("<" . 3)
                                   (">" . 3) ("<=" . 3) (">=" . 3) ("+" . 4) ("-" . 4) ("*" . 5)
                                   ("div" . 5) ("mod" . 5))
                           :test #'equal)))
             (truth (value) (if value 1 0))
             (expression (minimum)
               (let ((left (primary)))
                 (loop for precedence = (precedence (first tokens))
                       while (and precedence (> precedence minimum))
                       do (let* ((operator (pop tokens)) (right (expression precedence)))
                            (setf left
                                  (cond ((string= operator "orelse") (truth (or (true-p left) (true-p right))))
                                        ((string= operator "andalso") (truth (and (true-p left) (true-p right))))
                                        ((string= operator "=") (truth (= left right)))
                                        ((string= operator "<>") (truth (/= left right)))
                                        ((string= operator "<") (truth (< left right)))
                                        ((string= operator ">") (truth (> left right)))
                                        ((string= operator "<=") (truth (<= left right)))
                                        ((string= operator ">=") (truth (>= left right)))
                                        ((string= operator "+") (+ left right))
                                        ((string= operator "-") (- left right))
                                        ((string= operator "*") (* left right))
                                        ((string= operator "div") (floor left right))
                                        (t (mod left right))))))
                 left)))
      (true-p (expression 0)))))

(defun sml-cm-member-class (path class)
  "What the member PATH of a CM file is, given its class name CLASS or NIL.
Files that the tools `make' and `shell' make have to be there already."
  (let ((class (or (and class
                        (not (member class '("make" "shell") :test #'string-equal))
                        (string-downcase class))
                   (let ((type (pathname-type (uiop:parse-native-namestring path))))
                     (and type (string-downcase type))))))
    (cond ((member class '("sml" "sig" "fun" "ml") :test #'equal) :sml)
          ((equal class "cm") :cm)
          ((member class '("lex" "l" "mllex" "ml-lex") :test #'equal) :lex)
          ((member class '("grm" "y" "mlyacc" "ml-yacc") :test #'equal) :yacc)
          (t :other))))

(defun sml-cm-items (file)
  (let* ((words (sml-project-words (sml-cm-lines (uiop:read-file-string file) file) "():"))
         (members (or (rest (member "is" words :test #'equal))
                      (sml-project-error file "no list of members")))
         (libraries nil)
         (files nil))
    (loop while members
          do (let ((path (sml-project-path-word (pop members)))
                   (class nil)
                   (*sml-path-variables* *sml-path-variables*))
               (when (equal (first members) ":")
                 (pop members)
                 (setf class (sml-project-path-word (pop members))))
               (when (equal (first members) "(") ; options for a tool
                 (let ((depth 0) (options nil))
                   (loop (let ((word (pop members)))
                           (cond ((null word) (return))
                                 ((equal word "(") (incf depth))
                                 ((equal word ")") (decf depth)
                                  (when (zerop depth) (return)))
                                 (t (push word options)))))
                   ;; (bind:(anchor:NAME value:DIRECTORY))
                   (loop for (word nil name value nil directory)
                           on (nreverse options)
                         when (and (equal word "anchor") (equal value "value"))
                           do (push (cons (sml-project-path-word name)
                                          (uiop:native-namestring
                                           (merge-pathnames
                                            (uiop:parse-native-namestring
                                             (sml-project-path-word directory))
                                            (uiop:pathname-directory-pathname file))))
                                    *sml-path-variables*))))
               (let ((member (sml-project-member path file)))
                 (cond ((keywordp member)
                        (setf libraries (append libraries (sml-project-file-items member file))))
                       ((eq (sml-cm-member-class path class) :cm)
                        (setf libraries (append libraries (sml-project-file-items member file))))
                       ((eq (sml-cm-member-class path class) :other))
                       (t (setf files (append files (sml-project-file-items member file))))))))
    (append libraries (sort-sml-project-files files file))))

(defstruct (module-scan-block (:conc-name scan-block-))
  "A block of an SML file between a keyword and its `end', or the file: KIND
is its keyword, or :in after a `local's `in'; PARENS how many parentheses are
open around it; NAMES are the modules bound in it so far; PENDING those of
the declaration being read and PARAMETERS its functors' parameters; OPENED
is true after an `open' or `include' in it."
  kind (parens 0) (names nil) (pending nil) (parameters nil) (opened nil))

(defun sml-file-modules (path)
  (sml-token-modules (coerce (lex-sml (read-sml-source-file path)) 'list)))

(defun sml-token-modules (tokens)
  "Four values for the SML program TOKENS: the modules it defines at top
level, those it mentions but does not bind itself, and those of them that it
only mentions where they may come from a structure it has opened or a
signature it includes; and TOKENS.  They are lists of (KIND . NAME) with the kinds
:structure, :signature and :functor.
This only reads as much syntax as that takes."
  (let ((defined nil) (mentioned nil) (certain nil) (previous nil) (opening nil)
        (blocks (list (make-module-scan-block)))
        (parens 0)
        (header nil)          ; (KIND BLOCKS PARENS) between `structure' and `='
        (type-equals nil)     ; is the next `=' in the header a `where type's?
        (declaration nil)     ; what `and' goes on with
        (expect nil))         ; what identifiers are: see below
    (labels ((mention (kind name)
               (let ((name (subseq name 0 (position #\. name :start 1))))
                 (unless (some (lambda (block)
                                 (find-if (lambda (module)
                                            (and (string= (cdr module) name)
                                                 (eq (car module) kind)))
                                          (append (scan-block-parameters block)
                                                  (scan-block-names block))))
                               blocks)
                   (pushnew (cons kind name) mentioned :test #'equal)
                   (unless (and (eq kind :structure) (some #'scan-block-opened blocks))
                     (pushnew (cons kind name) certain :test #'equal)))))
             (in-header-p () (and header (eq (second header) blocks) (= (third header) parens)))
             (settle ()
               (let ((block (first blocks)))
                 (setf (scan-block-names block)
                       (append (scan-block-pending block) (scan-block-names block))
                       (scan-block-pending block) nil
                       (scan-block-parameters block) nil)))
             (bind (kind name)
               (cond
                 (header
                  (push (cons kind name) (scan-block-parameters (first blocks))))
                 ((> parens (scan-block-parens (first blocks)))
                  ;; F (structure A = B)
                  (setf header (list kind blocks parens) type-equals nil))
                 (t
                  (push (cons kind name) (scan-block-pending (first blocks)))
                  (when (every (lambda (block) (member (scan-block-kind block) '(nil :in))) blocks)
                    (pushnew (cons kind name) defined :test #'equal))
                  (setf header (list kind blocks parens) type-equals nil)))))
      (loop for (token next) on tokens do
        (let ((kind (sml-token-kind token)) (value (sml-token-value token)))
          (case kind
            (:long (unless (eq expect :signatures) (mention :structure value)))
            (:alnum
             (case (if (consp expect) (first expect) expect)
               (:name (bind (second expect) value) (setf expect nil))
               (:signature (mention :signature value) (setf expect nil))
               (:signatures (mention :signature value))
               (:structures (mention (if (and next (sml-token-reserved-p next :lparen))
                                         :functor
                                         :structure)
                                     value))))
            (:reserved
             ;; `structure A : S' in a signature has no `='.
             (when (and (in-header-p)
                        (member value '(:structure :signature :functor :type :eqtype :datatype :val
                                        :exception :sharing :include :open :end :fun :infix :infixr
                                        :nonfix :local))
                        (not (member previous '(:where :and))))
               (setf header nil))
             (case value
               ((:structure :signature :functor)
                (unless (or header (> parens (scan-block-parens (first blocks))))
                  (settle)
                  (setf declaration value))
                (setf expect (list :name value)))
               (:and
                (cond ((in-header-p))   ; where type ... and type ...
                      (header)
                      (t (settle)
                         (setf expect (and declaration (list :name declaration))))))
               (:type (setf type-equals (and (in-header-p) t) expect nil)
                (unless header (settle) (setf declaration nil)))
               ((:colon :seal)
                (setf expect (if (or header (eq expect :structures)) :signature nil)))
               (:equals
                (cond ((not (in-header-p)) (setf expect nil))
                      (type-equals (setf type-equals nil))
                      (t (setf expect (if (eq (first header) :signature) :signatures :structures)
                               header nil))))
               (:lparen (incf parens))
               (:rparen (decf parens))
               ((:struct :sig :let :local :abstype)
                (unless (or header (member value '(:struct :sig))) (settle))
                (push (make-module-scan-block :kind value :parens parens) blocks)
                (setf expect nil)
                (unless (member value '(:struct :sig)) (setf declaration nil)))
               (:in (settle) (setf expect nil)
                (setf (scan-block-kind (first blocks))
                      (if (eq (scan-block-kind (first blocks)) :local) :in :let-in)))
               (:end
                (let ((block (pop blocks)))
                  ;; What a `local' binds after its `in' is bound outside.
                  (when (and blocks (eq (scan-block-kind block) :in))
                    (setf (scan-block-names (first blocks))
                          (append (scan-block-pending block) (scan-block-names block)
                                  (scan-block-names (first blocks)))))
                  (unless blocks (push (make-module-scan-block) blocks))
                  (setf expect nil declaration :unknown)
                  (when (member (scan-block-kind block) '(:struct :sig))
                    ;; `and' goes on with the module bound to it.
                    (setf declaration (car (first (scan-block-pending (first blocks))))))))
               (:open (unless header (settle) (setf declaration nil)) (setf expect :structures))
               (:include (unless header (settle)) (setf expect :signatures))
               (:comma)
               (t (setf expect nil)
                (unless header
                  (when (member value '(:val :fun :sharing :eqtype :datatype :exception :infix :infixr :nonfix))
                    (settle)
                    (setf declaration nil)))))))
          ;; What `open' and `include' bring is in scope after their names.
          (when (and (eq kind :alnum) (member expect '(:structures :signatures))
                     (member opening '(:open :include)))
            (setf (scan-block-opened (first blocks)) t))
          (when (eq kind :reserved) (setf opening value))
          (setf previous value)))
      (values defined mentioned (set-difference mentioned certain :test #'equal)
              tokens))))

(defun sort-sml-project-files (items file)
  "ITEMS, the files of the CM description FILE, those that define a module
before those that mention it, otherwise in the order given."
  (let ((definers (make-hash-table :test #'equal))
        (needs (make-hash-table :test #'eq))) ; item -> list of (OTHER-ITEM . CERTAIN)
    (let ((mentions (loop for item in items
                          collect (multiple-value-bind (defined mentioned uncertain)
                                      (sml-file-modules (second item))
                                    (dolist (module defined)
                                      (setf (gethash module definers) item))
                                    (list item mentioned uncertain)))))
      (loop for (item mentioned uncertain) in mentions
            do (dolist (module mentioned)
                 (let ((other (gethash module definers)))
                   (when (and other (not (eq other item)))
                     (push (cons other (not (member module uncertain :test #'equal)))
                           (gethash item needs)))))))
    (loop
      (multiple-value-bind (sorted cycle) (sort-sml-project-items items needs)
        (unless cycle (return sorted))
        ;; An uncertain mention is no reason for a cycle.
        (let ((dropped nil))
          (loop for (item other) on (append cycle (list (first cycle)))
                while other
                do (when (find-if (lambda (need) (and (eq (car need) other) (not (cdr need))))
                                  (gethash item needs))
                     (setf (gethash item needs)
                           (remove-if (lambda (need) (and (eq (car need) other) (not (cdr need))))
                                      (gethash item needs))
                           dropped t)))
          (unless dropped
            (sml-project-error file "these files need each other: ~{~A~^, ~}"
                               (mapcar (lambda (item) (file-namestring (second item)))
                                       cycle))))))))

(defun sort-sml-project-items (items needs)
  "ITEMS sorted by NEEDS (see SORT-SML-PROJECT-FILES) and NIL, or NIL and a
list of items that each need the next, and the last the first."
  (let ((state (make-hash-table :test #'eq))
        (result nil))
    (labels ((visit (item trail)
               (case (gethash item state)
                 (:done)
                 (:visiting
                  (return-from sort-sml-project-items
                    (values nil (nreverse (append (ldiff trail (member item trail))
                                                  (list item))))))
                 (t
                  (setf (gethash item state) :visiting)
                  (loop for (other) in (reverse (gethash item needs))
                        do (visit other (cons item trail)))
                  (setf (gethash item state) :done)
                  (push item result)))))
      (dolist (item items) (visit item nil)))
    (values (nreverse result) nil)))

;;; Loading

(defun load-sml-project (file &key package verbose)
  "Load the program that FILE, an MLB, CM or SML file, describes into the SML
package PACKAGE (by default one named after FILE).  Returns the package.  The Lisp
code of its declarations is not kept for SML-LISP-SOURCE: a large program's
takes more memory than the program."
  (let* ((file (merge-pathnames file))
         (package (or package (pathname->sml-package-name file)))
         (*record-sml-lisp-source* nil))
    (loop for (kind value) in (sml-project-items file)
          do (when verbose
               (format t "~&;; ~A~%" value)
               (finish-output))
             (ecase kind
               (:file (load-sml-file value :package package))
               (:program (run-sml-program-text value package))))
    (ensure-sml-package package)))

(defun run-sml-program-text (text package)
  (uiop:with-temporary-file (:pathname path :stream stream :type "sml")
    (write-string text stream)
    :close-stream
    (load-sml-file path :package package)))
