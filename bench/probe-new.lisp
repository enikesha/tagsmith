;;; The probe of this library: READ-AUDIO-FILE, timed with everything it answers.
;;;
;;;   sbcl ... --load bench/jsonl.lisp --load bench/probe-new.lisp [--values] < paths
(ql:quickload :tagsmith :silent t)
(in-package #:tagsmith-bench)

(defun read-new (path)
  (tagsmith:read-audio-file (sb-ext:parse-native-namestring path)))

(defun describe-new (file)
  (flet ((name (keyword) (and keyword (string-downcase keyword))))
    (list "container" (name (tagsmith:audio-file-container file))
          "codec" (name (tagsmith:audio-file-codec file))
          "sample_rate" (tagsmith:audio-file-sample-rate file)
          "channels" (tagsmith:audio-file-channels file)
          "bits_per_sample" (tagsmith:audio-file-bits-per-sample file)
          "duration" (let ((d (tagsmith:audio-file-duration file))) (and d (float d 1d0)))
          "bit_rate" (tagsmith:audio-file-bit-rate file)
          "encoder" (tagsmith:audio-file-encoder file)
          "vbr_quality" (tagsmith:audio-file-vbr-quality file)
          "tags" (loop for (key . values) in (tagsmith:audio-file-tags file)
                       collect key collect values))))

(run-probe #'read-new #'describe-new)
