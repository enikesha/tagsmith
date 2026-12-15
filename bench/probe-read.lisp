;;; Standalone batch reader probe for opt-in corpus verification (no Quicklisp required).
;;;
;;; Reads native file paths one per line from stdin and emits one JSON line per path on stdout,
;;; distinguishing recognized files, unrecognized files (NIL), malformed-file conditions,
;;; I/O errors, timeouts, unexpected conditions, and picture-read errors.
;;;
;;;   sbcl --script bench/probe-read.lisp < paths.txt
;;;   TAGSMITH_PORTABLE_IO=1 sbcl --script bench/probe-read.lisp < paths.txt
(require :asdf)
(when (uiop:getenv "TAGSMITH_PORTABLE_IO")
  (pushnew :tagsmith-portable-io *features*))
(asdf:load-asd (truename (merge-pathnames "../tagsmith.asd" *load-truename*)))
(asdf:load-system :tagsmith)
(load (merge-pathnames "jsonl.lisp" *load-truename*))

(defparameter *probe-timeout-seconds* 30)

(defun describe-audio-file (file picture-bytes picture-error)
  (flet ((kw-name (keyword) (and keyword (string-downcase (symbol-name keyword)))))
    (list "status" "ok"
          "container" (kw-name (tagsmith:audio-file-container file))
          "codec" (kw-name (tagsmith:audio-file-codec file))
          "lossless" (and (tagsmith:audio-file-lossless-p file) t)
          "sample_rate" (tagsmith:audio-file-sample-rate file)
          "channels" (tagsmith:audio-file-channels file)
          "bits_per_sample" (tagsmith:audio-file-bits-per-sample file)
          "duration" (let ((d (tagsmith:audio-file-duration file)))
                       (and d (float d 1d0)))
          "bit_rate" (tagsmith:audio-file-bit-rate file)
          "encoder" (tagsmith:audio-file-encoder file)
          "vbr_quality" (tagsmith:audio-file-vbr-quality file)
          "pictures" (length (tagsmith:audio-file-pictures file))
          "picture_bytes" picture-bytes
          "picture_error" picture-error
          "tags" (loop for (key . values) in (tagsmith:audio-file-tags file)
                       collect key collect values))))

(defun read-all-pictures (file)
  (handler-case
      (let ((total 0))
        (dolist (pic (tagsmith:audio-file-pictures file))
          (let ((bytes (tagsmith:read-picture-data file pic)))
            (incf total (length bytes))))
        (values total nil))
    (serious-condition (condition)
      (values 0 (format nil "~A: ~A"
                        (string-downcase (symbol-name (type-of condition)))
                        condition)))))

(defun probe-one (path-string)
  (let* ((native-path (sb-ext:parse-native-namestring path-string))
         (start (tagsmith-bench:now-ns)))
    (handler-case
        (sb-ext:with-timeout *probe-timeout-seconds*
          (let* ((file (tagsmith:read-audio-file native-path))
                 (ns (- (tagsmith-bench:now-ns) start)))
            (if file
                (multiple-value-bind (pic-bytes pic-error) (read-all-pictures file)
                  (values t ns (describe-audio-file file pic-bytes pic-error)))
                (values nil ns (list "status" "unrecognized")))))
      (tagsmith:malformed-file (condition)
        (values nil (- (tagsmith-bench:now-ns) start)
                (list "status" "malformed"
                      "error_type" (string-downcase (symbol-name (type-of condition)))
                      "error" (princ-to-string condition))))
      (sb-ext:timeout ()
        (values nil (- (tagsmith-bench:now-ns) start)
                (list "status" "timeout"
                      "error_type" "timeout"
                      "error" (format nil "Timed out after ~Ds" *probe-timeout-seconds*))))
      ((or file-error stream-error) (condition)
        (values nil (- (tagsmith-bench:now-ns) start)
                (list "status" "io_error"
                      "error_type" (string-downcase (symbol-name (type-of condition)))
                      "error" (princ-to-string condition))))
      (serious-condition (condition)
        (values nil (- (tagsmith-bench:now-ns) start)
                (list "status" "unexpected_error"
                      "error_type" (string-downcase (symbol-name (type-of condition)))
                      "error" (princ-to-string condition)))))))

(let ((out (make-string-output-stream)))
  (loop for line = (read-line *standard-input* nil)
        while line
        when (plusp (length line))
          do (multiple-value-bind (ok ns fields) (probe-one line)
               (tagsmith-bench:write-result line ok ns fields out)
               (write-string (get-output-stream-string out) *standard-output*)
               (finish-output *standard-output*))))
