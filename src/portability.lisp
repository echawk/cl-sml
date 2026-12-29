(in-package #:cl-sml)

(defun make-portable-weak-eq-hash-table ()
  #+sbcl (make-hash-table :test #'eq :weakness :key)
  #-sbcl (make-hash-table :test #'eq))

(defun make-portable-synchronized-eq-hash-table (&key weak)
  "An EQ hash table that threads may read and write at once, with weak
keys when WEAK and the host has them.  ABCL's hash tables are synchronized
already."
  #+sbcl (if weak
             (make-hash-table :test 'eq :synchronized t :weakness :key)
             (make-hash-table :test 'eq :synchronized t))
  #+ecl (progn weak (make-hash-table :test 'eq :synchronized t))
  #-(or sbcl ecl) (progn weak (make-hash-table :test 'eq)))

(defun call-with-portable-thread-stack-size (size thunk)
  "Call THUNK, which makes a thread, so that the thread gets a control stack
of SIZE bytes where the host lets one choose (SBCL; elsewhere THUNK is
just called).  SIZE NIL means the host's default."
  #+sbcl (if size
             (let ((old (sb-alien:extern-alien "thread_control_stack_size"
                                               sb-alien:unsigned)))
               (setf (sb-alien:extern-alien "thread_control_stack_size"
                                            sb-alien:unsigned)
                     size)
               (unwind-protect (funcall thunk)
                 (setf (sb-alien:extern-alien "thread_control_stack_size"
                                              sb-alien:unsigned)
                       old)))
             (funcall thunk))
  #-sbcl (progn size (funcall thunk)))

(declaim (inline portable-closure-first-value))
(defun portable-threads-with-stack-size-p ()
  "Can CALL-ON-PORTABLE-THREAD give a new thread a stack of its own size?"
  #+(and sbcl sb-thread) t
  #-(and sbcl sb-thread) nil)

(defun call-on-portable-thread (stack-size specials thunk)
  "THUNK's values, THUNK called on a new thread with a control stack of
STACK-SIZE bytes and the special variables SPECIALS bound to their values
here (a new thread otherwise sees their global values); this thread waits
for it, and passes it an interactive interrupt (Ctrl-C) as a BREAK.  Where
PORTABLE-THREADS-WITH-STACK-SIZE-P is false, THUNK is called here."
  #+(and sbcl sb-thread)
  (let* ((values (mapcar #'symbol-value specials))
         (thread (call-with-portable-thread-stack-size
                  stack-size
                  (lambda ()
                    (sb-thread:make-thread
                     (lambda ()
                       (progv specials values
                         (multiple-value-list (funcall thunk))))
                     :name "cl-sml (large stack)")))))
    (loop
      (handler-case
          (return (values-list (sb-thread:join-thread thread :default nil)))
        (sb-sys:interactive-interrupt ()
          (sb-thread:interrupt-thread
           thread (lambda () (break "Interactive interrupt")))))))
  #-(and sbcl sb-thread)
  (progn stack-size specials (funcall thunk)))

(defun portable-closure-first-value (function)
  "The first value FUNCTION closes over, or NIL where FUNCTION is no
closure or the host does not tell."
  #+sbcl (and (sb-kernel:closurep function)
              (sb-kernel:%closure-index-ref function 0))
  #-sbcl (progn function nil))

(defmacro portable-truly-the (type form)
  "FORM, whose value the compiler may take to be of TYPE without checking."
  #+sbcl `(sb-ext:truly-the ,type ,form)
  #-sbcl `(the ,type ,form))

(defun portable-jump-table-declaration (enable)
  "Optimize qualities that let the compiler (SBCL) compile a CASE to a
jump table when ENABLE, and that forbid it otherwise; NIL elsewhere."
  ;; Older SBCLs (Ubuntu 24.04's 2.2.9) have no such quality.
  #+#.(cl:if (cl:and (cl:find-package "SB-C") (cl:find-symbol "JUMP-TABLE" "SB-C")) '(and) '(or))
  `((,(find-symbol "JUMP-TABLE" "SB-C") ,(if enable 1 0)))
  #-#.(cl:if (cl:and (cl:find-package "SB-C") (cl:find-symbol "JUMP-TABLE" "SB-C")) '(and) '(or))
  (progn enable nil))

;;; SML strings are made by the run time and the Basis as fresh strings
;;; (SUBSEQ, CONCATENATE, COERCE, MAKE-STRING, READ-LINE), never with a fill
;;; pointer or displaced.  SBCL's are then simple; other hosts are not
;;; assumed to say so.
(deftype sml-string ()
  "The CL type of every SML string (declared by the compiler)."
  #+sbcl 'simple-string
  #-sbcl 'string)

(defparameter *portable-fixnum-int-p*
  #+sbcl t #-sbcl nil
  "Is SML's Int.int exactly the host's fixnums?  (SBCL's are 63 bits, as
cl-sml's Int is; other hosts' fixnums are narrower.)")

;;; The optimize policy of the Lisp the compiler emits (ROADMAP item 6),
;;; declared in each function it generates rather than proclaimed, so that
;;; loading SML never changes the policy of other Lisp code.  SML programs
;;; loop by tail recursion: the compiler turns a function's calls to itself
;;; in tail position into jumps on every implementation, and SBCL also
;;; merges the other tail calls, but only below DEBUG 3, so no policy here
;;; reaches it.
(defvar *sml-optimize-policy*
  (let ((setting (uiop:getenv "CL_SML_POLICY")))
    (if (member setting '(nil "") :test #'equal)
        :default
        (intern (string-upcase setting) :keyword)))
  "The optimize policy of compiled SML: :DEFAULT (safe, and the CL compiler
may optimize as usual), :DEBUG (full run-time checks and more debugging
information, still with tail calls merged), :CHECKED (as :DEFAULT, but
with SAFETY 3: every type cl-sml declares is checked, which tests that
the declarations hold), :FAST (SPEED 3, SAFETY 0: the
CL compiler trusts the types cl-sml declares; SML's own checks, such as
Overflow, Div and Subscript, stay, so SML semantics do not change), or a
list of OPTIMIZE
qualities such as ((SPEED 3) (SAFETY 1) (DEBUG 1)).  Read when SML is
compiled.  The environment variable CL_SML_POLICY (\"debug\", \"checked\",
\"fast\") sets it when cl-sml is loaded.")

(defun sml-optimize-qualities ()
  (case *sml-optimize-policy*
    (:default '((speed 1) (safety 1) (debug 1)))
    (:checked '((speed 1) (safety 3) (debug 1)))
    (:debug '((speed 0) (safety 3) (debug 2)))
    (:fast '((speed 3) (safety 0) (debug 0)))
    (t *sml-optimize-policy*)))

(defun portable-tail-call-declarations ()
  `((declare (optimize ,@(sml-optimize-qualities)))))

(defun portable-sml-lambda-form (name arg body)
  #+sbcl (if name
             `(sb-int:named-lambda ,(format nil "sml:~A" name) (,arg)
                ,@(portable-tail-call-declarations)
                ,body)
             `(lambda (,arg) ,@(portable-tail-call-declarations) ,body))
  #-sbcl (progn name `(lambda (,arg) ,@(portable-tail-call-declarations) ,body)))

#+sbcl
(progn
  (declaim (type boolean *sml-float-traps-masked*))
  (defvar *sml-float-traps-masked* nil
    "Has WITH-PORTABLE-FLOAT-TRAPS-MASKED masked the float traps in this
thread, in the dynamic extent of the code running?")
  (declaim (sb-ext:always-bound *sml-float-traps-masked*)))

;;; SML reals are IEEE doubles whose operations never trap: overflow gives an
;;; infinity, invalid operations a NaN.  SBCL and ECL trap by default; ABCL
;;; only signals overflow and underflow from its transcendental functions.
(defvar *sml-rounding-mode* 0
  "The rounding mode of SML's real arithmetic, by its number in
IEEEReal.rounding_mode: 0 to nearest, 1 down, 2 up, 3 to zero.")

#+sbcl
(defun set-host-rounding-mode (mode)
  (sb-int:set-floating-point-modes
   :rounding-mode (aref #(:nearest :negative-infinity :positive-infinity :zero) mode)))

(defun portable-set-rounding-mode (mode)
  "Set *SML-ROUNDING-MODE*; false when the host has only rounding to nearest.
The host's own mode is changed while SML runs (with the float traps masked)
and put back after, as Lisp's compiler and printer rely on it."
  #+sbcl (progn (setf *sml-rounding-mode* mode)
                (when *sml-float-traps-masked* (set-host-rounding-mode mode))
                t)
  #-sbcl (eql mode 0))

#+sbcl
(defmacro with-sml-rounding-mode (&body body)
  "BODY, run with the float traps just masked."
  (let ((outermost (gensym "OUTERMOST")))
    `(let ((,outermost (not *sml-float-traps-masked*))
           (*sml-float-traps-masked* t))
       (when (and ,outermost (/= *sml-rounding-mode* 0))
         (set-host-rounding-mode *sml-rounding-mode*))
       (unwind-protect (progn ,@body)
         (when (and ,outermost (/= *sml-rounding-mode* 0))
           (set-host-rounding-mode 0))))))

(defmacro with-portable-float-traps-masked (&body body)
  #+sbcl `(sb-int:with-float-traps-masked (:invalid :divide-by-zero :overflow :inexact)
            (with-sml-rounding-mode ,@body))
  #+ecl (let ((traps (gensym "TRAPS")))
          `(let ((,traps (ext:trap-fpe 'last nil)))
             (unwind-protect
                  (progn (ext:trap-fpe t nil) ,@body)
               (ext:trap-fpe ,traps t))))
  #+abcl (let ((overflow (gensym "OVERFLOW"))
               (underflow (gensym "UNDERFLOW")))
           `(let ((,overflow (sys:float-overflow-mode))
                  (,underflow (sys:float-underflow-mode)))
              (unwind-protect
                   (progn (sys:float-overflow-mode nil)
                          (sys:float-underflow-mode nil)
                          ,@body)
                (sys:float-overflow-mode ,overflow)
                (sys:float-underflow-mode ,underflow))))
  #-(or sbcl ecl abcl) `(progn ,@body))

;;; Setting the floating-point modes is slow (on arm64 SBCL, masking and
;;; restoring the traps around one multiplication made it about 70 times
;;; slower), and so is reading them on x86-64 SBCL (a foreign call).  So
;;; compiled SML masks the traps once per function, and only when it has not
;;; masked them already, which *SML-FLOAT-TRAPS-MASKED* tells (it has
;;; whenever SML calls SML): WITH-SML-IEEE-FLOATS around the body of each
;;; function that does real arithmetic, and SML-IEEE around each real
;;; operation, which needs nothing more inside such a body (it sees the
;;; symbol macro %SML-FLOATS-MASKED bound to T) and tests that first
;;; elsewhere (at top level, in code compiled apart).  A function value
;;; made inside such a body has a WITH-SML-IEEE-FLOATS of its own, as it
;;; may be called after the body returns.

(define-symbol-macro %sml-floats-masked nil)

(defmacro sml-float-traps-masked-p ()
  "Has SML masked the float traps already?  (Always false on hosts where
that is not recorded.)"
  #+sbcl '*sml-float-traps-masked*
  #-sbcl nil)

(defmacro with-sml-ieee-floats (&body body)
  "BODY, the body of a compiled SML function, run with the float traps
masked and with its SML-IEEE forms compiled for that."
  (let ((function (gensym "IEEE-BODY")))
    `(flet ((,function ()
              (symbol-macrolet ((%sml-floats-masked t))
                ,@body)))
       (if (sml-float-traps-masked-p)
           (,function)
           (with-portable-float-traps-masked (,function))))))

(defmacro sml-ieee (form &environment environment)
  "FORM, real arithmetic, with IEEE results (infinities and NaNs) rather
than traps."
  (if (macroexpand-1 '%sml-floats-masked environment)
      form
      `(if (sml-float-traps-masked-p)
           ,form
           (with-portable-float-traps-masked ,form))))

(defun portable-float-nan ()
  #+ecl (ext:nan)
  #+sbcl (with-portable-float-traps-masked
          (- sb-ext:double-float-positive-infinity
             sb-ext:double-float-positive-infinity))
  #+(and (not ecl) (not sbcl))
  (let ((zero 0d0))
    (handler-case
        (with-portable-float-traps-masked (/ zero zero))
      (arithmetic-error (condition)
        (error "This Lisp cannot produce an IEEE NaN: ~A" condition)))))

(defmacro portable-double-nan-p (x)
  "Is the double X a NaN?  Open-coded where the host has a primitive."
  ;; SBCL 2.2.9 on x86-64 calls FLOAT-NAN-P with X boxed; its bits need no
  ;; box.
  #+(and sbcl x86-64) `(> (logand (sb-kernel:double-float-bits ,x) #x7FFFFFFFFFFFFFFF)
                          #x7FF0000000000000)
  #+(and sbcl (not x86-64)) `(sb-ext:float-nan-p ,x)
  #-sbcl `(portable-float-nan-p ,x))

(defun portable-float-nan-p (x)
  #+ecl (and (floatp x) (ext:float-nan-p x))
  #+sbcl (and (floatp x) (sb-ext:float-nan-p x))
  #+(and (not ecl) (not sbcl))
  (and (floatp x) (/= x x)))

(defun portable-float-infinite-p (x)
  (declare (ignorable x))
  #+ecl (and (floatp x) (ext:float-infinity-p x))
  #+sbcl (and (floatp x) (sb-ext:float-infinity-p x))
  #+(and (not ecl) (not sbcl))
  (and (floatp x)
       (not (portable-float-nan-p x))
       (or (> x most-positive-double-float)
           (< x (- most-positive-double-float)))))

(defun portable-float-infinity (negativep)
  #+ecl (if negativep ext:double-float-negative-infinity
                         ext:double-float-positive-infinity)
  #+sbcl (if negativep sb-ext:double-float-negative-infinity
                         sb-ext:double-float-positive-infinity)
  #+(and (not ecl) (not sbcl))
  (let ((zero 0d0))
    (or (handler-case
            (with-portable-float-traps-masked
              (/ (if negativep -1d0 1d0) zero))
          (arithmetic-error () nil))
      (if negativep (- most-positive-double-float)
          most-positive-double-float))))

(defun portable-command-line-arguments ()
  (uiop:command-line-arguments))

(defun portable-control-stack-size ()
  "The size in bytes of the current thread's control stack, or NIL where
that is not known."
  #+sbcl (- (sb-sys:sap-int (sb-vm::current-thread-offset-sap
                             sb-vm::thread-control-stack-end-slot))
            (sb-sys:sap-int (sb-vm::current-thread-offset-sap
                             sb-vm::thread-control-stack-start-slot)))
  #-sbcl nil)

(declaim (inline portable-round))
(defun portable-round (x)
  "The integer nearest to the finite real X, ties to even, in each mode of
*SML-ROUNDING-MODE* (SBCL's ROUND of a float goes by the host's)."
  (values (if (eql *sml-rounding-mode* 0) (round x) (round (rational x)))))

(defun portable-fround (x)
  "PORTABLE-ROUND's integer as a double."
  (cond ((eql *sml-rounding-mode* 0) (values (fround x)))
        ((>= (abs x) (scale-float 1d0 52)) x)
        (t (coerce (portable-round x) 'double-float))))

(defun portable-monotonic-nanoseconds ()
  "Nanoseconds of a clock that never goes back, from some fixed time."
  (macrolet ((clock ()
               (or #+sbcl
                   ;; SBCL's GET-INTERNAL-REAL-TIME reads a coarse clock, a
                   ;; tick of which is some milliseconds.  Older SBCLs do not
                   ;; name the other one.
                   (let ((read (find-symbol "CLOCK-GETTIME" "SB-UNIX"))
                         (clock (find-symbol "CLOCK-MONOTONIC" "SB-UNIX")))
                     (setf clock (if (and clock (boundp clock))
                                     (symbol-value clock)
                                     #+linux 1))
                     (and read clock (fboundp read)
                          `(multiple-value-bind (seconds nanoseconds) (,read ,clock)
                             (+ (* seconds 1000000000) nanoseconds))))
                   '(round (* (get-internal-real-time) 1000000000)
                           internal-time-units-per-second))))
    (clock)))

(defconstant +sml-max-single+ (* (1- (ash 1 24)) (ash 1 104))
  "The greatest finite IEEE single, an integer.")

(defun portable-rational-to-double (q &optional (rounding #'round) singlep)
  "The double nearest to the rational Q, ties to even, or NIL when Q is
beyond the double range.  ROUNDING may be FLOOR or CEILING, for the nearest
double on that side of a positive Q.  With SINGLEP the result is the nearest
number that an IEEE single can hold, still as a double.  Hosts' COERCE and readers do not all round
correctly (ECL reads 1d23 one ulp too high), so this uses integer
arithmetic; only exactly representable values are handed to the host."
  (cond
    ((and (integerp q) (< (abs q) (if singlep (expt 2 24) (expt 2 53))))
     (coerce q 'double-float))
    ((minusp q)
     (let ((magnitude (portable-rational-to-double (- q) rounding singlep)))
       (and magnitude (- magnitude))))
    (t
     ;; 2^l <= q < 2^(l+1); the result has 53 (24) significant bits, fewer
     ;; when it is subnormal.
     (let ((l (- (integer-length (numerator q)) (integer-length (denominator q)))))
       (when (< q (expt 2 l))
         (decf l))
       (let* ((e (if singlep (max (- l 23) -149) (max (- l 52) -1074)))
              (n (funcall rounding q (expt 2 e))))
         (when (<= (* n (expt 2 e))
                    (if singlep +sml-max-single+ most-positive-double-float))
           (with-portable-float-traps-masked
             (scale-float (coerce n 'double-float) e))))))))

(defun portable-flonum-to-digits (value &optional singlep)
  "Return K and DIGITS such that the positive double VALUE is 0.DIGITS * 10^K,
with DIGITS the shortest string that reads back as VALUE, for SINGLEP as an
IEEE single, which VALUE must be able to be.  This is the
free-format algorithm of Burger and Dybvig, \"Printing Floating-Point
Numbers Quickly and Accurately\" (PLDI 1996).  It only uses integer
arithmetic, so every host prints the same digits; FORMAT's and the reader's
float conversions differ between implementations."
  (when (zerop value)
    (return-from portable-flonum-to-digits (values 0 "0")))
  (multiple-value-bind (f e) (integer-decode-float (coerce value 'double-float))
    ;; Subnormals have the minimum exponent; some hosts normalize them.
    (if singlep
        (let ((shift (max (- (integer-length f) 24) (- -149 e))))
          (setf f (ash f (- shift)) e (+ e shift)))
        (loop while (< e -1074)
              do (setf f (ash f -1) e (1+ e))))
    (let ((high-ok (evenp f))
          (low-ok (evenp f))
          (digits (make-string-output-stream))
          r s m+ m-)
      (labels ((generate (k)
                 (loop
                   (multiple-value-bind (d remainder) (truncate (* r 10) s)
                     (setf r remainder
                           m+ (* m+ 10)
                           m- (* m- 10))
                     (let ((tc1 (or (< r m-) (and low-ok (= r m-))))
                           (tc2 (or (> (+ r m+) s) (and high-ok (= (+ r m+) s)))))
                       (when (or tc1 tc2)
                         (write-char (digit-char (cond ((not tc1) (1+ d))
                                                       ((not tc2) d)
                                                       ((< (* r 2) s) d)
                                                       (t (1+ d))))
                                     digits)
                         (return (values k (get-output-stream-string digits))))
                       (write-char (digit-char d) digits)))))
               (scale ()
                 (let ((k 0))
                   (loop while (or (> (+ r m+) s) (and high-ok (= (+ r m+) s)))
                         do (setf s (* s 10))
                            (incf k))
                   (loop while (and (> r m-)
                                    (let ((x (* (+ r m+) 10)))
                                      (or (< x s) (and (not high-ok) (= x s)))))
                         do (setf r (* r 10)
                                  m+ (* m+ 10)
                                  m- (* m- 10))
                            (decf k))
                   (generate k))))
        (let ((hidden-bit-only (= f (if singlep (expt 2 23) (expt 2 52)))))
          (if (>= e 0)
              (let ((be (expt 2 e)))
                (if hidden-bit-only
                    (setf m- be m+ (* be 2) r (* f m+ 2) s 4)
                    (setf r (* f be 2) s 2 m+ be m- be)))
              (if (and hidden-bit-only (/= e (if singlep -149 -1074)))
                  (setf m- 1 m+ 2 r (* f 4) s (* (expt 2 (- 1 e)) 2))
                  (setf r (* f 2) s (* (expt 2 (- e)) 2) m+ 1 m- 1))))
        (scale)))))

;;; Copies of this process, which only some hosts can make.

(defun portable-fork ()
  "Fork this process: 0 in the new process, whose id the old one gets.  NIL
where the host cannot do that."
  #+(and sbcl unix)
  (progn
    (require :sb-posix)
    ;; It fails when there are other threads.
    (ignore-errors (uiop:symbol-call '#:sb-posix '#:fork)))
  #-(and sbcl unix) nil)

(defun portable-wait-for-fork (pid waitp)
  "The exit code of the process PID that PORTABLE-FORK made, or 128 and the
signal that ended it, or NIL when it has not ended yet and WAITP is false."
  (declare (ignorable pid waitp))
  #+(and sbcl unix)
  (multiple-value-bind (ended status)
      (uiop:symbol-call '#:sb-posix '#:waitpid pid (if waitp 0 1)) ; 1 is WNOHANG
    (and (eql ended pid)
         (let ((signal (logand status #x7f)))
           (if (zerop signal) (ldb (byte 8 8) status) (+ 128 signal))))))

;;; Files.  Where the host has no function for it, a command does it.

(defun portable-run-file-command (&rest command)
  "Run COMMAND, a program and its arguments; its output, and true when it
succeeds."
  (multiple-value-bind (output error status)
      (uiop:run-program command :ignore-error-status t :output '(:string :stripped t))
    (declare (ignore error))
    (values output (eql status 0))))

(defun portable-file-access-p (path mode)
  "May this process read (MODE #\\r), write (#\\w) or execute (#\\x) the file
that the string PATH names?"
  #+(and sbcl unix)
  (zerop (sb-alien:alien-funcall
          (sb-alien:extern-alien "access" (function sb-alien:int sb-alien:c-string sb-alien:int))
          path (ecase mode (#\r 4) (#\w 2) (#\x 1))))
  #-(and sbcl unix)
  (nth-value 1 (portable-run-file-command "test" (format nil "-~C" mode) path)))

(defun portable-file-status (path followp)
  "What POSIX's stat (lstat unless FOLLOWP) says of the file that the string
PATH names: a list of its device, serial number, mode with the kind of file,
links, user, group, size, and the Unix times of access, modification and
change; or NIL.  Without a call to the system the times are 0, and so is the
device."
  #+(and sbcl unix)
  (multiple-value-bind (okp dev ino mode nlink uid gid rdev size atime mtime ctime)
      (if followp (sb-unix:unix-stat path) (sb-unix:unix-lstat path))
    (declare (ignore rdev))
    (and okp (list dev ino mode nlink uid gid size atime mtime ctime)))
  #-(and sbcl unix)
  (multiple-value-bind (line okp)
      (portable-run-file-command "ls" (if followp "-dilnL" "-diln") path)
    (when okp
      (destructuring-bind (ino mode nlink uid gid size &rest rest)
          (remove "" (uiop:split-string line) :test #'string=)
        (declare (ignore rest))
        (list 0 (parse-integer ino) (parse-file-mode mode) (parse-integer nlink)
              (parse-integer uid) (parse-integer gid)
              (or (parse-integer size :junk-allowed t) 0) 0 0 0)))))

(defun parse-file-mode (string)
  "The number for a mode as ls writes it, such as \"-rwxr-sr-x\"."
  (let ((kind (ecase (char string 0)
                (#\- #o100000) (#\d #o040000) (#\l #o120000) (#\c #o020000) (#\b #o060000)
                (#\p #o010000) (#\s #o140000))))
    (loop for i from 1 to 9
          for char = (char string i)
          for bit = (ash 1 (- 9 i))
          do (case char
               (#\-)
               ((#\s #\t) (incf kind (+ bit (ash #o4000 (- (floor (1- i) 3))))))
               ((#\S #\T) (incf kind (ash #o4000 (- (floor (1- i) 3)))))
               (t (incf kind bit))))
    kind))

(defun portable-rename-file (old new)
  "Give the file or directory OLD the name NEW, both strings; true when that
succeeds.  (RENAME-FILE would fill in what NEW lacks from OLD.)"
  #+(and sbcl unix)
  (values (sb-unix:unix-rename old new))
  #-(and sbcl unix)
  (nth-value 1 (portable-run-file-command "mv" "-f" "--" old new)))

(defun portable-read-link (path)
  "Where the symbolic link that the string PATH names leads."
  (values (portable-run-file-command "readlink" "--" path)))

(defun portable-set-file-time (path seconds)
  "Set the times of the file PATH to SECONDS since 1970, or to now when NIL;
true when that succeeds."
  (nth-value 1 (if seconds
                   (portable-run-file-command
                    "env" "TZ=UTC0" "touch" "-t"
                    (multiple-value-bind (second minute hour day month year)
                        (decode-universal-time (+ seconds 2208988800) 0)
                      (format nil "~4,'0D~2,'0D~2,'0D~2,'0D~2,'0D.~2,'0D" year month day hour minute second))
                    "--" path)
                   (portable-run-file-command "touch" "--" path))))
