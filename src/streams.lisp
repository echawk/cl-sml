(in-package #:cl-sml)

;;; StreamIO: functional streams over the host streams of TextIO and BinIO.
;;;
;;; An input stream (SML-IN) is a position in a list of buffers which the
;;; reader extends when a program first reads past its end, so that reading
;;; from the same SML-IN again gives the same elements.  The end of the
;;; stream is a buffer without elements; what follows it is asked of the
;;; host again (a terminal may have more).
;;;
;;; A TextIO or BinIO stream is its host stream, read and written directly,
;;; until a program takes or sets its StreamIO stream (getInstream,
;;; setOutstream, ...).  From then on it has a cell, which holds its current
;;; StreamIO stream; mkInstream and mkOutstream make a cell of its own.

(defstruct sml-in-source
  "READ returns the next buffer (empty at the end), CLOSE closes the host
stream, READY tells whether READ would not block.  STREAM is the host
stream, or a standard stream as SML-TEXT-IO-STREAM knows it."
  stream read close ready empty (closed nil))

(defun sml-current-host (stream)
  "The host stream of STREAM now: that of a standard stream is what Lisp's
variable holds at the time, which a REPL or a caller may rebind."
  (if (keywordp stream) (sml-text-io-stream stream) stream))

(defstruct sml-in-buffer source data (next nil))

(defstruct (sml-in (:constructor make-sml-in (buffer index))) buffer index)

(defstruct sml-out stream (mode :block) textual)

(defun sml-out-host (out)
  (sml-current-host (sml-out-stream out)))

(defstruct (sml-out-position (:constructor make-sml-out-position (out position)))
  out position)

(defun (setf sml-stream-cell) (cell stream)
  (with-sml-runtime-lock ()
    (unless *sml-stream-cells*
      (setf *sml-stream-cells* (make-portable-synchronized-eq-hash-table :weak t))))
  (setf (gethash stream *sml-stream-cells*) cell))

(defun sml-host-file-p (stream)
  "Is STREAM a file on a disk, whose elements are all there already?"
  (and (typep stream 'file-stream)
       (let ((length (ignore-errors (file-length stream))))
         (and length (plusp length)))))

(defun sml-text-chunk (stream standard)
  "The characters STREAM has ready, at least one unless it is at its end.
STANDARD: see SML-READ-TEXT-CHAR."
  (cond
    ((not (open-stream-p stream)) "")
    ((and (not standard) (sml-host-file-p stream))
     (let* ((buffer (make-string 4096))
            (end (read-sequence buffer stream)))
       (if (= end (length buffer)) buffer (subseq buffer 0 end))))
    (t (let ((first (sml-read-text-char stream standard)))
         (if first
             (with-output-to-string (out)
               (write-char first out)
               (loop repeat 4095
                     while (or (and *sml-pending-input* (assoc stream *sml-pending-input*))
                               (listen stream))
                     for char = (sml-read-text-char stream standard)
                     while char
                     do (write-char char out)))
             "")))))

(defun sml-bin-chunk (in)
  "The bytes the SML-BIN-INSTREAM IN has ready, likewise."
  (let ((stream (sml-bin-instream-stream in))
        (pending (shiftf (sml-bin-instream-pending in) nil)))
    (cond
      (pending (vector pending))
      ((not (open-stream-p stream)) (vector))
      ((sml-host-file-p stream)
       (let* ((buffer (make-array 4096))
              (end (read-sequence buffer stream)))
         (subseq buffer 0 end)))
      (t (let ((byte (read-byte stream nil nil)))
           (if byte (vector byte) (vector)))))))

(defun sml-in-start (source)
  (make-sml-in (make-sml-in-buffer :source source :data (sml-in-source-empty source)) 1))

(defun sml-in-ended (empty)
  "A stream that is at its end for good."
  (sml-in-start (make-sml-in-source :closed t :empty empty)))

(defun sml-host-ready-p (stream)
  (or (not (open-stream-p stream))
      (typep stream 'string-stream)
      (sml-host-file-p stream)
      (listen stream)))

(defun sml-host-in (stream)
  "A StreamIO stream of what the host stream of the TextIO or BinIO input
STREAM has yet to give."
  (sml-in-start
   (if (sml-bin-instream-p stream)
       (make-sml-in-source
        :stream (sml-bin-instream-stream stream) :empty (vector)
        :read (lambda () (sml-bin-chunk stream))
        :ready (lambda () (or (sml-bin-instream-pending stream)
                              (sml-host-ready-p (sml-bin-instream-stream stream))))
        :close (lambda (function)
                 (sml-close-stream (sml-bin-instream-stream stream) function)))
       (flet ((host () (sml-text-io-stream stream)))
         (make-sml-in-source
          :stream stream :empty ""
          :read (lambda () (sml-text-chunk (host) (keywordp stream)))
          :ready (lambda () (sml-host-ready-p (host)))
          :close (lambda (function) (sml-close-stream (host) function)))))))

(defun sml-next-in-buffer (buffer function)
  "The buffer after BUFFER, read when it has not been yet."
  (or (sml-in-buffer-next buffer)
      (let* ((source (sml-in-buffer-source buffer))
             (host (sml-current-host (sml-in-source-stream source))))
        (flet ((next ()
                 ;; Another thread may have read it before this had the lock.
                 (or (sml-in-buffer-next buffer)
                     (setf (sml-in-buffer-next buffer)
                           (make-sml-in-buffer
                            :source source
                            :data (if (sml-in-source-closed source)
                                      (sml-in-source-empty source)
                                      (with-sml-stream-errors (host function)
                                        (funcall (sml-in-source-read source)))))))))
          (if host
              (with-sml-stream-lock (host) (next))
              (next))))))

(defun sml-in-settle (in function)
  "The buffer and index of the next element of IN.  At the end of the stream,
the buffer is empty and the index 0; an index past an empty buffer is after
that end."
  (let ((buffer (sml-in-buffer in))
        (index (sml-in-index in)))
    (loop
      (let ((length (length (the vector (sml-in-buffer-data buffer)))))
        (when (or (< index length) (and (zerop length) (zerop index)))
          (return (values buffer index)))
        (setf buffer (sml-next-in-buffer buffer function)
              index 0)))))

(defun sml-in-element (in function)
  "The next element of IN and the stream after it, or NIL and IN."
  (multiple-value-bind (buffer index) (sml-in-settle in function)
    (let ((data (sml-in-buffer-data buffer)))
      (if (zerop (length data))
          (values nil in)
          (values (aref data index) (make-sml-in buffer (1+ index)))))))

(defun sml-in-available (in function)
  "What of IN has been read already, or can be read at once, and the stream
after it; nothing at the end of the stream, which is passed."
  (multiple-value-bind (buffer index) (sml-in-settle in function)
    (let ((data (sml-in-buffer-data buffer)))
      (values (if (zerop index) data (subseq data index))
              (make-sml-in buffer (max 1 (length data)))))))

(defun sml-in-append (pieces empty)
  "The vectors PIECES, of the type of EMPTY, as one."
  (cond ((null pieces) empty)
        ((null (rest pieces)) (first pieces))
        (t (let* ((length (reduce #'+ pieces :key #'length))
                  (result (if (stringp empty) (make-string length) (make-array length)))
                  (start 0))
             (dolist (piece pieces result)
               (replace result piece :start1 start)
               (incf start (length piece)))))))

(defun sml-in-elements (in count function)
  "The next COUNT elements of IN (all when COUNT is NIL), or fewer at the end
of the stream, and the stream after them.  An end of the stream is passed
when COUNT is NIL or there was nothing before it."
  (when (and count (minusp count))
    (sml-raise-named-exception "Size"))
  (let ((pieces nil)
        (empty (sml-in-source-empty (sml-in-buffer-source (sml-in-buffer in)))))
    (loop
      (when (eql count 0) (return))
      (multiple-value-bind (buffer index) (sml-in-settle in function)
        (let* ((data (sml-in-buffer-data buffer))
               (end (if count (min (length data) (+ index count)) (length data))))
          (when (zerop (length data))
            (setf in (make-sml-in buffer (if (and count pieces) 0 1)))
            (return))
          (push (if (and (zerop index) (= end (length data))) data (subseq data index end))
                pieces)
          (when count (decf count (- end index)))
          (setf in (make-sml-in buffer end)))))
    (values (sml-in-append (nreverse pieces) empty) in)))

(defun sml-in-line (in function)
  "The next line of the text stream IN, with its newline (supplied when the
stream ends without one), and the stream after it, or NIL and IN."
  (let ((pieces nil))
    (loop
      (multiple-value-bind (buffer index) (sml-in-settle in function)
        (let* ((data (sml-in-buffer-data buffer))
               (newline (position #\Newline (the string data) :start index)))
          (when (zerop (length data))
            (return (if pieces
                        (values (sml-in-append (nreverse (cons (string #\Newline) pieces)) "")
                                (make-sml-in buffer 0))
                        (values nil in))))
          (push (subseq data index (and newline (1+ newline))) pieces)
          (setf in (make-sml-in buffer (if newline (1+ newline) (length data))))
          (when newline
            (return (values (sml-in-append (nreverse pieces) "") in))))))))

(defun sml-in-at-end-p (in function)
  (zerop (length (sml-in-buffer-data (sml-in-settle in function)))))

(defun sml-in-can-input (in count function)
  "StreamIO.canInput: SOME of how many of the next COUNT elements can be read
without waiting, or NONE when that would wait for the first."
  (when (minusp count)
    (sml-raise-named-exception "Size"))
  (let ((buffer (sml-in-buffer in))
        (index (sml-in-index in))
        (found 0))
    (loop
      (let ((length (length (sml-in-buffer-data buffer))))
        (cond
          ((and (zerop length) (zerop index)) (return)) ; the end
          ((< index length)
           (incf found (- length index))
           (when (>= found count) (return)))
          ;; What is not here yet is not waited for.
          ((and (plusp found) (null (sml-in-buffer-next buffer))) (return))
          ((null (sml-in-buffer-next buffer))
           (let ((source (sml-in-buffer-source buffer)))
             (unless (or (sml-in-source-closed source)
                         (funcall (sml-in-source-ready source)))
               (return-from sml-in-can-input (sml-none-value))))))
        (setf buffer (sml-next-in-buffer buffer function)
              index 0)))
    (sml-some-value (min found count))))

(defun sml-in-close (in function)
  (let ((source (sml-in-buffer-source (sml-in-buffer in))))
    (unless (sml-in-source-closed source)
      (setf (sml-in-source-closed source) t)
      (funcall (sml-in-source-close source) function)))
  (sml-unit))

;;; Input from an imperative stream that has a cell.

(defun sml-get-in (stream)
  "getInstream: the current StreamIO stream of the TextIO or BinIO STREAM,
which reads through it from now on."
  (sml-in-cell-in
   (or (sml-stream-cell stream)
       (setf (sml-stream-cell stream)
             (make-sml-in-cell :in (sml-host-in stream))))))

(defun sml-set-in (tuple)
  (let* ((stream (sml-tuple-first tuple))
         (in (sml-tuple-second tuple))
         (cell (sml-stream-cell stream)))
    (if cell
        (setf (sml-in-cell-in cell) in)
        (setf (sml-stream-cell stream) (make-sml-in-cell :in in)))
    (sml-unit)))

(defun sml-cell-read (cell function &rest arguments)
  "The first value of FUNCTION, an operation on the stream in CELL; the
second is the stream CELL then holds."
  (multiple-value-bind (value in) (apply function (sml-in-cell-in cell) arguments)
    (setf (sml-in-cell-in cell) in)
    value))

(defun sml-cell-close-in (cell function)
  (let* ((in (sml-in-cell-in cell))
         (empty (sml-in-source-empty (sml-in-buffer-source (sml-in-buffer in)))))
    (sml-in-close in function)
    (setf (sml-in-cell-in cell) (sml-in-ended empty))
    (sml-unit)))

;;; Output.

(defun sml-host-out (stream textual)
  "The StreamIO stream of the TextIO (when TEXTUAL) or BinIO output STREAM."
  (let ((host (if textual (sml-text-io-stream stream) stream)))
    (make-sml-out :stream stream :textual textual
                  :mode (cond ((eq stream :text-io-stderr) :none)
                              ((and textual (interactive-stream-p host)) :line)
                              (t :block)))))

(defun sml-get-out (stream textual)
  "getOutstream, which flushes STREAM."
  (let ((out (sml-out-cell-out
              (or (sml-stream-cell stream)
                  (setf (sml-stream-cell stream)
                        (make-sml-out-cell :out (sml-host-out stream textual)))))))
    (sml-out-flush out "getOutstream")
    out))

(defun sml-set-out (tuple textual)
  (let ((stream (sml-tuple-first tuple))
        (out (sml-tuple-second tuple)))
    (sml-get-out stream textual)
    (setf (sml-out-cell-out (sml-stream-cell stream)) out)
    (sml-unit)))

(defun sml-out-flush (out function)
  (sml-flush-stream (sml-out-host out) function))

(defun sml-out-write (out data function)
  "Write DATA, a vector of elements or one element, to OUT."
  (let ((host (sml-out-host out)))
    (with-sml-output (host function)
      (if (sml-out-textual out)
          (sml-write-text data host (keywordp (sml-out-stream out)))
          (flet ((put (byte) (write-byte (ldb (byte 8 0) byte) host)))
            (if (integerp data) (put data) (map nil #'put data))))
      (when (case (sml-out-mode out)
              (:none t)
              (:line (and (sml-out-textual out)
                          (if (characterp data)
                              (char= data #\Newline)
                              (find #\Newline (the string data))))))
        (finish-output host))))
  (sml-unit))

(defun sml-out-get-position (out function)
  "getPosOut: IO.Io, with cause IO.RandomAccessNotSupported, when the host
stream has no positions."
  (let ((host (sml-out-host out)))
    (sml-check-out-stream-open host function)
    (sml-out-flush out function)
    (make-sml-out-position
     out (or (and (typep host 'file-stream) (ignore-errors (file-position host)))
             (sml-raise-io function (sml-stream-name host) "no random access"
                           "IO.RandomAccessNotSupported")))))

(defun sml-out-set-position (position function)
  "setPosOut: the stream of POSITION, which writes there next."
  (let* ((out (sml-out-position-out position))
         (host (sml-out-host out)))
    (sml-check-out-stream-open host function)
    (sml-out-flush out function)
    (with-sml-stream-errors (host function)
      (file-position host (sml-out-position-position position)))
    out))

(defun sml-stream-result (value in)
  "VALUE and IN as SOME (VALUE, IN), or NONE when VALUE is NIL."
  (if value (sml-some-value (sml-tuple value in)) (sml-none-value)))

(defun sml-out-mode-number (out)
  (position (sml-out-mode out) #(:none :line :block)))

(defparameter *sml-stream-io-primitives*
  (flet ((pair (function)
           (lambda (tuple) (funcall function (sml-tuple-first tuple) (sml-tuple-second tuple))))
         (reading (function)
           (lambda (in) (multiple-value-bind (value in) (funcall function in)
                          (sml-tuple value in)))))
    `(("StreamIO.input" . ,(reading (lambda (in) (sml-in-available in "StreamIO.input"))))
      ("StreamIO.input1"
       . ,(lambda (in)
            (multiple-value-call #'sml-stream-result (sml-in-element in "StreamIO.input1"))))
      ("StreamIO.inputN"
       . ,(pair (lambda (in count)
                  (multiple-value-call #'sml-tuple
                    (sml-in-elements in count "StreamIO.inputN")))))
      ("StreamIO.inputAll"
       . ,(reading (lambda (in) (sml-in-elements in nil "StreamIO.inputAll"))))
      ("StreamIO.inputLine"
       . ,(lambda (in)
            (multiple-value-call #'sml-stream-result (sml-in-line in "StreamIO.inputLine"))))
      ("StreamIO.canInput"
       . ,(pair (lambda (in count) (sml-in-can-input in count "StreamIO.canInput"))))
      ("StreamIO.endOfStream" . ,(lambda (in) (sml-in-at-end-p in "StreamIO.endOfStream")))
      ("StreamIO.closeIn" . ,(lambda (in) (sml-in-close in "StreamIO.closeIn")))
      ("StreamIO.output" . ,(pair (lambda (out data) (sml-out-write out data "StreamIO.output"))))
      ("StreamIO.output1" . ,(pair (lambda (out data) (sml-out-write out data "StreamIO.output1"))))
      ("StreamIO.flushOut" . ,(lambda (out) (sml-out-flush out "StreamIO.flushOut")))
      ("StreamIO.closeOut"
       . ,(lambda (out) (sml-close-stream (sml-out-host out) "StreamIO.closeOut")))
      ;; 0 is IO.NO_BUF, 1 LINE_BUF, 2 BLOCK_BUF.
      ("StreamIO.setBufferMode"
       . ,(pair (lambda (out mode)
                  (setf (sml-out-mode out) (aref #(:none :line :block) mode))
                  (when (eql mode 0) (sml-out-flush out "StreamIO.setBufferMode"))
                  (sml-unit))))
      ("StreamIO.getBufferMode" . ,#'sml-out-mode-number)
      ("StreamIO.getPosOut" . ,(lambda (out) (sml-out-get-position out "StreamIO.getPosOut")))
      ("StreamIO.setPosOut"
       . ,(lambda (position) (sml-out-set-position position "StreamIO.setPosOut")))
      ("ImperativeIO.canInput"
       . ,(pair (lambda (stream count)
                  (sml-in-can-input (sml-get-in stream) count "canInput"))))
      ("ImperativeIO.mkInstream" . ,(lambda (in) (make-sml-in-cell :in in)))
      ("ImperativeIO.getInstream" . ,#'sml-get-in)
      ("ImperativeIO.setInstream" . ,#'sml-set-in)
      ("ImperativeIO.mkOutstream" . ,(lambda (out) (make-sml-out-cell :out out)))
      ("TextIO.getOutstream" . ,(lambda (stream) (sml-get-out stream t)))
      ("TextIO.setOutstream" . ,(lambda (tuple) (sml-set-out tuple t)))
      ("BinIO.getOutstream" . ,(lambda (stream) (sml-get-out stream nil)))
      ("BinIO.setOutstream" . ,(lambda (tuple) (sml-set-out tuple nil)))))
  "The primitives of StreamIO, for characters and bytes alike, and those that
connect it with TextIO and BinIO: name -> function.")

