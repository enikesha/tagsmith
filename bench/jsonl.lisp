;;; The Lisp probes' side of the harness: the same JSON Lines the reference probes write (bench/ref),
;;; a nanosecond clock, and the loop over paths on stdin.
(defpackage #:tagsmith-bench
  (:use #:cl)
  (:export #:now-ns #:write-json-string #:write-result #:run-probe))
(in-package #:tagsmith-bench)

(defconstant +clock-monotonic+ #+darwin 6 #-darwin 1
  "CLOCK_MONOTONIC, which SBCL doesn't name. (GET-INTERNAL-REAL-TIME reads Linux's coarse clock, which
moves in steps of 4 ms.)")

(declaim (inline now-ns))
(defun now-ns ()
  (multiple-value-bind (sec nsec) (sb-unix:clock-gettime +clock-monotonic+)
    (+ (* sec 1000000000) nsec)))

(defun write-json-string (string stream)
  (write-char #\" stream)
  (loop for c across string
        for code = (char-code c)
        do (cond ((or (char= c #\") (char= c #\\)) (write-char #\\ stream) (write-char c stream))
                 ((< code #x20) (format stream "\\u~4,'0x" code))
                 (t (write-char c stream))))
  (write-char #\" stream))

(defun write-value (value stream)
  (etypecase value
    (string (write-json-string value stream))
    (integer (format stream "~D" value))
    (real (format stream "~,6F" value))
    ((member t) (write-string "true" stream))
    (list ; a plist of string keys is an object, a list of strings an array
     (if (and value (stringp (first value)) (consp (rest value)) (listp (second value)))
         (write-object value stream)
         (progn (write-char #\[ stream)
                (loop for (v . more) on value do (write-value v stream) (when more (write-char #\, stream)))
                (write-char #\] stream))))))

(defun write-object (plist stream)
  (write-char #\{ stream)
  (loop for (key value . more) on plist by #'cddr
        do (write-json-string key stream) (write-char #\: stream) (write-value value stream)
           (when more (write-char #\, stream)))
  (write-char #\} stream))

(defun write-result (path ok ns fields stream)
  "One line: path, ok, ns, then FIELDS, a plist of JSON key strings and values; NIL values are left out."
  (write-string "{\"path\":" stream)
  (write-json-string path stream)
  (format stream ",\"ok\":~:[false~;true~],\"ns\":~D" ok ns)
  (loop for (key value) on fields by #'cddr
        when value do (write-char #\, stream) (write-json-string key stream) (write-char #\: stream)
                      (write-value value stream))
  (write-char #\} stream)
  (terpri stream))

(defparameter *file-seconds* 30
  "A reader that takes longer than this over one file has hung on it; the file counts as not read.")

(defun run-probe (read-file describe &key (output *standard-output*))
  "For each path on stdin: time (READ-FILE path), then, when --values was given, write
(DESCRIBE result) as fields to OUTPUT. READ-FILE returns NIL or signals for a file it can't read."
  (let ((values-p (member "--values" sb-ext:*posix-argv* :test #'string=))
        (out (make-string-output-stream)))
    (loop for path = (read-line *standard-input* nil)
          while path
          do (let* ((start (now-ns))
                    (result (handler-case (sb-ext:with-timeout *file-seconds* (funcall read-file path))
                              (serious-condition () nil)))
                    (ns (- (now-ns) start)))
               (write-result path (and result t) ns
                             (and result values-p (funcall describe result))
                             out)
               (write-string (get-output-stream-string out) output)))
    (finish-output output)))
