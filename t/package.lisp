(defpackage #:tagsmith/tests
  (:use #:cl #:fiveam)
  (:import-from #:tagsmith
                #:read-audio-file #:tag #:tag-values)
  (:export #:run-tests))
(in-package #:tagsmith/tests)

(def-suite tagsmith)
(in-suite tagsmith)

(defun run-tests ()
  "Runs the suite; true when every test passed."
  (run! 'tagsmith))

(defun fixture (name)
  (asdf:system-relative-pathname :tagsmith/tests (concatenate 'string "t/fixtures/" name)))

(defun octets (&rest parts)
  "One octet vector of PARTS: integers are octets, strings their Latin-1 octets, vectors themselves."
  (let ((out (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (dolist (part parts (coerce out 'tagsmith::octets))
      (etypecase part
        (integer (vector-push-extend part out))
        (string (loop for c across part do (vector-push-extend (char-code c) out)))
        (vector (loop for o across part do (vector-push-extend o out)))))))

(defun file-octets (path)
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((octets (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence octets in)
      octets)))

(defun u16le (n)
  (octets (ldb (byte 8 0) n) (ldb (byte 8 8) n)))

(defun u64le (n)
  (apply #'octets (loop for i below 8 collect (ldb (byte 8 (* i 8)) n))))

(defmacro with-temporary-file ((path octets &key (type "bin")) &body body)
  "Runs BODY with PATH naming a temporary file that holds OCTETS, deleted afterwards."
  `(let ((,path (uiop:with-temporary-file (:pathname p :type ,type :keep t) p)))
     (unwind-protect
          (progn (with-open-file (out ,path :direction :output :element-type '(unsigned-byte 8)
                                            :if-exists :supersede)
                   (write-sequence ,octets out))
                 ,@body)
       (delete-file ,path))))

(defmacro with-write-copy ((path bytes) &body body)
  (let ((out (gensym "OUT")))
    `(uiop:with-temporary-file (:stream ,out :pathname ,path :type "flac"
                                :direction :output :element-type '(unsigned-byte 8))
       (write-sequence ,bytes ,out)
       :close-stream
       ,@body)))

(defun pad (string length)
  (octets string (make-array (- length (length string)) :element-type '(unsigned-byte 8) :initial-element 0)))

(defun u32le (n) (octets (ldb (byte 8 0) n) (ldb (byte 8 8) n) (ldb (byte 8 16) n) (ldb (byte 8 24) n)))

(defun u32 (n) (octets (ldb (byte 8 24) n) (ldb (byte 8 16) n) (ldb (byte 8 8) n) (ldb (byte 8 0) n)))

(defun zeros (count) (make-array count :element-type '(unsigned-byte 8) :initial-element 0))
