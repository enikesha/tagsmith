;;;; Native SBCL performance benchmark harness for Tagsmith.
;;;;
;;;; Usage:
;;;;   sbcl --dynamic-space-size 4096 --noinform --non-interactive --script bench/perf/tagsmith_bench.lisp \
;;;;        --op <OP> --list <TSV> [--warmup-list <TSV>] [--rounds N] [--warmup W] [--cover <JPEG>]

(require :asdf)

(let ((asd (or (uiop:getenv "TAGSMITH_ASD")
               (merge-pathnames "../../tagsmith.asd" *load-truename*))))
  (when (uiop:getenv "TAGSMITH_PORTABLE_IO")
    (pushnew :tagsmith-portable-io *features*))
  (asdf:load-asd (truename asd))
  (let ((*standard-output* (make-broadcast-stream))
        (*error-output* (make-broadcast-stream))
        (*trace-output* (make-broadcast-stream)))
    (asdf:load-system :tagsmith)))

(defpackage #:tagsmith-perf
  (:use #:cl))
(in-package #:tagsmith-perf)

(defconstant +clock-monotonic+ #+darwin 6 #-darwin 1)

(declaim (inline now-ns))
(defun now-ns ()
  (multiple-value-bind (sec nsec) (sb-unix:clock-gettime +clock-monotonic+)
    (+ (* sec 1000000000) nsec)))

(defun split-tab (line)
  (loop with len = (length line)
        with start = 0
        for pos = (position #\Tab line :start start)
        collect (subseq line start (or pos len))
        while pos
        do (setf start (1+ pos))))

(defun load-tsv (path)
  (with-open-file (in path :external-format :utf-8)
    (loop for line = (read-line in nil)
          while line
          when (plusp (length line))
            collect (destructuring-bind (file-path fmt track-num title artist)
                        (split-tab line)
                      (list :path (sb-ext:parse-native-namestring file-path)
                            :path-str file-path
                            :format fmt
                            :track track-num
                            :title title
                            :artist artist)))))

(defun read-file-octets (path)
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((buf (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence buf in)
      buf)))

(defun write-json-string (s stream)
  (write-char #\" stream)
  (loop for c across s
        for code = (char-code c)
        do (cond ((or (char= c #\") (char= c #\\))
                  (write-char #\\ stream)
                  (write-char c stream))
                 ((< code #x20)
                  (format stream "\\u~4,'0x" code))
                 (t (write-char c stream))))
  (write-char #\" stream))

(defun emit-result (round entry ok ns metric err stream)
  (format stream "{\"round\":~D,\"path\":" round)
  (write-json-string (getf entry :path-str) stream)
  (write-string ",\"format\":" stream)
  (write-json-string (getf entry :format) stream)
  (format stream ",\"ok\":~:[false~;true~],\"ns\":~D,\"metric\":~D" ok ns metric)
  (when err
    (write-string ",\"error\":" stream)
    (write-json-string err stream))
  (write-line "}" stream))

(defun run-one (op entry cover-picture)
  (let ((path (getf entry :path))
        (title (getf entry :title))
        (artist (getf entry :artist))
        (track (getf entry :track)))
    (cond
      ((string= op "read_meta")
       (let ((file (tagsmith:read-audio-file path)))
         (unless file (error "Unrecognized audio file"))
         (let ((tags (tagsmith:audio-file-tags file)))
           ;; Touch audio properties so work matches C++ and Mutagen
           (tagsmith:audio-file-duration file)
           (tagsmith:audio-file-sample-rate file)
           (tagsmith:audio-file-channels file)
           (tagsmith:audio-file-bit-rate file)
           (length tags))))
      ((string= op "read_artwork")
       (let ((file (tagsmith:read-audio-file path)))
         (unless file (error "Unrecognized audio file"))
         (let ((pic (first (tagsmith:audio-file-pictures file))))
           (unless pic (error "No embedded picture found"))
           (let ((bytes (tagsmith:read-picture-data file pic)))
             (unless (and bytes (plusp (length bytes)))
               (error "Empty picture data"))
             (length bytes)))))
      ((string= op "write_small")
       (multiple-value-bind (file changed-p)
           (tagsmith:update-tags
            path
            (list (list "TITLE" (concatenate 'string "Edited — " title))
                  '("COMMENT" "Updated in small-edit perf benchmark")))
         (declare (ignore file))
         (if changed-p 1 0)))
      ((string= op "write_batch")
       (multiple-value-bind (file changed-p)
           (tagsmith:update-tags
            path
            (list (list "TITLE" (concatenate 'string "Remastered — " title))
                  '("ARTIST" "Jan Morgenstern")
                  '("ALBUM" "Sintel (10th Anniversary Collector's Edition)")
                  '("ALBUMARTIST" "Jan Morgenstern")
                  '("DATE" "2020")
                  '("GENRE" "Soundtrack" "Orchestral")
                  (list "TRACKNUMBER" track)
                  '("DISCNUMBER" "1")
                  '("COMMENT" "Batch-tagged with Picard-style metadata update")
                  '("LABEL")))
         (declare (ignore file))
         (if changed-p 1 0)))
      ((string= op "write_noop")
       (multiple-value-bind (file changed-p)
           (tagsmith:update-tags
            path
            (list (list "TITLE" title)
                  (list "ARTIST" artist)))
         (declare (ignore file))
         (if changed-p 1 0)))
      ((string= op "write_cover")
       (multiple-value-bind (file changed-p)
           (tagsmith:update-pictures path (list cover-picture))
         (declare (ignore file))
         (if changed-p 1 0)))
      (t (error "Unknown op: ~A" op)))))

(defun parse-args (argv)
  (let ((opts (make-hash-table :test #'equal)))
    (loop while argv
          for flag = (pop argv)
          do (cond ((member flag '("--op" "--list" "--warmup-list" "--rounds" "--warmup" "--cover")
                            :test #'string=)
                    (setf (gethash flag opts) (pop argv)))
                   (t (error "Unknown argument: ~A" flag))))
    opts))

(defun main ()
  (let* ((opts (parse-args (uiop:command-line-arguments)))
         (op (or (gethash "--op" opts) (error "--op required")))
         (list-path (or (gethash "--list" opts) (error "--list required")))
         (warmup-list-path (gethash "--warmup-list" opts))
         (rounds (parse-integer (or (gethash "--rounds" opts) "1")))
         (warmup (parse-integer (or (gethash "--warmup" opts) "0")))
         (cover-path (gethash "--cover" opts))
         (cover-picture (when cover-path
                          (tagsmith:make-picture :data (read-file-octets cover-path)
                                                 :mime-type "image/jpeg"
                                                 :type 3
                                                 :description "")))
         (entries (load-tsv list-path))
         (warmup-entries (when warmup-list-path (load-tsv warmup-list-path))))
    ;; Warmup pass(es) outside timing
    (when warmup-entries
      (dolist (e warmup-entries)
        (ignore-errors (run-one op e cover-picture))))
    (loop repeat warmup do
      (dolist (e entries)
        (ignore-errors (run-one op e cover-picture))))
    ;; Timed rounds
    (let ((buf (make-string-output-stream)))
      (dotimes (round rounds)
        (dolist (entry entries)
          (let ((ok t) (metric 0) (err nil) (ns 0))
            (let ((start (now-ns)))
              (handler-case
                  (setf metric (run-one op entry cover-picture))
                (serious-condition (c)
                  (setf ok nil err (princ-to-string c))))
              (setf ns (- (now-ns) start)))
            (emit-result round entry ok ns metric err buf)))
        (write-string (get-output-stream-string buf) *standard-output*)
        (finish-output *standard-output*)))))

(main)
