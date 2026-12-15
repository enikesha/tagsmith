;;; Where a parser's octets come from: an open file, read in whole regions at a time, never past its
;;; end. Reading past it, like any other way a file can contradict its own structure, signals
;;; MALFORMED-FILE.
(in-package #:tagsmith)

(define-condition tagsmith-error (error) ())

(define-condition malformed-file (tagsmith-error)
  ((path :initarg :path :initform nil :accessor malformed-file-path)
   (reason :initarg :reason :reader malformed-file-reason))
  (:report (lambda (c stream)
             (format stream "~@[~A: ~]~A" (malformed-file-path c) (malformed-file-reason c))))
  (:documentation "A file that is of a known format but contradicts it: truncated, or with sizes and
offsets that point outside it. READ-AUDIO-FILE fills in the path."))

(defun malformed (control &rest arguments)
  (error 'malformed-file :reason (apply #'format nil control arguments)))

(defconstant +window-size+ (* 16 1024)
  "How much a short read brings in at once. Parsers read headers a few octets at a time, mostly close
together; one window serves many of them, and costs one seek on a disk like one header would.")

(defstruct (source (:constructor make-source (handle size &key range-reader)))
  (handle nil :read-only t)
  (size 0 :type index :read-only t)
  (range-reader nil :type (or null function) :read-only t)
  (position 0 :type index)
  ;; The octets of the last window read, from WINDOW-START for WINDOW-LENGTH octets
  (window nil :type (or null octets))
  (window-start 0 :type index)
  (window-length 0 :type index)
  (window-reusable-p nil :type boolean))

(define-condition simple-file-error (file-error simple-condition) ())

(declaim (ftype (function (source index index) octets) read-source-range)
         (ftype (function (source index octets index) octets) read-source-range-into))

(defmacro with-source ((var path) &body body)
  "Runs BODY with VAR bound to a source on the file at PATH, closed afterwards."
  `(let ((,var (open-source ,path)))
     (unwind-protect (progn ,@body)
       (close-source ,var))))

(declaim (inline source-octets))
(defun source-octets (source offset length)
  (let ((reader (source-range-reader source)))
    (if reader (funcall reader source offset length) (read-source-range source offset length))))

(defun read-stream-range-into (source offset buffer length)
  (let ((stream (source-handle source)))
    (unless (or (= offset (source-position source)) (file-position stream offset))
      (malformed "could not seek to octet ~D" offset))
    (let ((read (read-sequence buffer stream :end length)))
      (setf (source-position source) (+ offset read))
      (unless (= read length)
        (malformed "read ~D of ~D octets at ~D" read length offset)))
    buffer))

(defun read-stream-range (source offset length)
  (read-stream-range-into source offset (make-array length :element-type '(unsigned-byte 8)) length))

(defun source-octets-into (source offset buffer length)
  "Fill BUFFER[0..LENGTH) with octets from SOURCE starting at OFFSET."
  (declare (type source source) (type index offset length) (type octets buffer))
  (when (zerop length) (return-from source-octets-into buffer))
  (let ((reader (source-range-reader source)))
    (cond ((null reader)
           (read-source-range-into source offset buffer length))
          ((eq reader #'read-stream-range)
           (read-stream-range-into source offset buffer length))
          (t
           (let ((window (source-window source))
                 (window-start (source-window-start source))
                 (window-length (source-window-length source)))
             (if (and window (<= window-start offset)
                      (<= (+ offset length) (+ window-start window-length)))
                 (replace buffer window :end1 length :start2 (- offset window-start))
                 (replace buffer (funcall reader source offset length) :end1 length)))
           buffer))))

(defun read-octets (source offset length &key (partial nil))
  "The LENGTH octets of SOURCE at OFFSET. With PARTIAL, as many of them as the file holds (perhaps
none); otherwise a region the file doesn't hold whole is malformed."
  (declare (type source source) (type index offset length) (optimize speed (safety 1)))
  (let* ((size (source-size source))
         (available (if (< offset size) (min length (- size offset)) 0))
         (end (+ offset available)))
    (declare (type index size available end))
    (when (and (< available length) (not partial))
      (malformed "needs ~D octets at ~D, but the file ends at ~D" length offset size))
    (let ((window (source-window source))
          (window-start (source-window-start source))
          (window-length (source-window-length source)))
      (cond ((zerop available)
             (make-array 0 :element-type '(unsigned-byte 8)))
            ((and window (<= window-start offset) (<= end (+ window-start window-length)))
             (subseq window (- offset window-start) (- end window-start)))
            ((< available +window-size+)
             (let* ((start (min offset (max 0 (- size +window-size+))))
                    (fill-len (min +window-size+ (- size start))))
               (declare (type index start fill-len))
               (if (or (null (source-range-reader source))
                       (eq (source-range-reader source) #'read-stream-range))
                   (let ((buf (if (and window (source-window-reusable-p source)
                                       (>= (length window) fill-len))
                                  window
                                  (let ((new (make-array (min +window-size+ size)
                                                         :element-type '(unsigned-byte 8))))
                                    (setf (source-window source) new
                                          (source-window-reusable-p source) t)
                                    new))))
                     (source-octets-into source start buf fill-len)
                     (setf (source-window-start source) start
                           (source-window-length source) fill-len)
                     (subseq buf (- offset start) (- end start)))
                   (let ((new (the octets (source-octets source start fill-len))))
                     (setf (source-window source) new
                           (source-window-start source) start
                           (source-window-length source) (length new)
                           (source-window-reusable-p source) nil)
                     (subseq new (- offset start) (- end start))))))
            (t
             (source-octets source offset available))))))

(defun read-tail (source length)
  "The last LENGTH octets of SOURCE, or all of it when it is shorter, with the offset they start at."
  (let ((start (max 0 (- (source-size source) length))))
    (values (read-octets source start (- (source-size source) start)) start)))
