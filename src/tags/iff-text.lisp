;;; Tag-family encodings and raw record boundaries for RIFF INFO lists and AIFF native text chunks.
(in-package #:tagsmith)

(defparameter +riff-info-keys+
  '(("IART" . "ARTIST") ("ICMT" . "COMMENT") ("ICOP" . "COPYRIGHT") ("ICRD" . "DATE")
    ("IENG" . "ENGINEER") ("IGNR" . "GENRE") ("INAM" . "TITLE") ("IPRD" . "ALBUM")
    ("IPRT" . "TRACKNUMBER") ("ITRK" . "TRACKNUMBER") ("ISFT" . "ENCODING") ("ISRC" . "ISRC"))
  "The properties of RIFF INFO list chunks.")

(defparameter +riff-info-write-keys+
  '(("ARTIST" . "IART") ("COMMENT" . "ICMT") ("COPYRIGHT" . "ICOP") ("DATE" . "ICRD")
    ("ENGINEER" . "IENG") ("GENRE" . "IGNR") ("TITLE" . "INAM") ("ALBUM" . "IPRD")
    ("TRACKNUMBER" . "IPRT") ("ENCODING" . "ISFT") ("ISRC" . "ISRC"))
  "Canonical RIFF INFO chunk IDs for writing.")

(defparameter +aiff-text-keys+
  '(("NAME" . "TITLE") ("AUTH" . "ARTIST") ("(c) " . "COPYRIGHT") ("ANNO" . "COMMENT"))
  "The properties of AIFF native text chunks.")

(defun iff-chunk-bytes (id body endian)
  "Wrap BODY in an 8-byte IFF/RIFF chunk header with ID and even-byte padding."
  (let* ((size (length body))
         (pad (logand size 1)))
    (when (> size #xffffffff)
      (unsupported-update "Metadata chunk exceeds 32-bit IFF size limit"))
    (let ((out (make-array (+ 8 size pad) :element-type '(unsigned-byte 8) :initial-element 0)))
      (dotimes (i 4) (setf (aref out i) (char-code (char id i))))
      (if (eq endian :little)
          (store-u32le out 4 size)
          (store-u32be out 4 size))
      (replace out body :start1 8)
      out)))

(defun iff-text-value-representable-p (value &optional (extra-bytes 0))
  "Whether VALUE round-trips losslessly through DECODE-8-BIT-TEXT and TRIM-TEXT."
  (and (writable-tag-value-p value)
       (not (char= (char value (1- (length value))) #\Space))
       (let ((encoded (encode-utf-8 value)))
         (and encoded (<= (+ (length encoded) extra-bytes) #xffffffff)))))

(defun riff-info-representable-p (key values)
  (and (assoc key +riff-info-write-keys+ :test #'string=)
       (= (length values) 1)
       (iff-text-value-representable-p (first values) 1)))

(defun aiff-text-representable-p (key values)
  (and (rassoc key +aiff-text-keys+ :test #'string=)
       (= (length values) 1)
       (iff-text-value-representable-p (first values) 0)))

(defun decode-riff-info-value (octets)
  (trim-text (decode-8-bit-text octets 0 (text-end octets 0 (length octets) :latin-1))))

(defun decode-aiff-text-value (octets)
  (trim-text (decode-8-bit-text octets 0 (length octets))))

(defun encode-riff-info-chunk (chunk-id value)
  (iff-chunk-bytes chunk-id (concatenate 'octets (encode-utf-8 value) #(0)) :little))

(defun encode-aiff-text-chunk (chunk-id value)
  (iff-chunk-bytes chunk-id (encode-utf-8 value) :big))

(defstruct (iff-raw-chunk (:constructor make-iff-raw-chunk
                                          (id header-start start end next &optional extended-size-p)))
  "A strictly validated IFF/RIFF/RF64 chunk boundary, including its header and even-byte pad."
  (id "" :type string)
  (header-start 0 :type index)
  (start 0 :type index)
  (end 0 :type index)
  (next 0 :type index)
  (extended-size-p nil))

(defun strict-iff-chunks (source start end endian)
  "Walk IFF/RIFF chunks from START to END strictly, rejecting truncation, missing pad bytes, or trailing garbage."
  (let ((offset start)
        (chunks nil))
    (loop while (< offset end)
          do (unless (<= (+ offset 8) end)
               (malformed "Truncated IFF chunk header at ~D" offset))
             (let* ((header (read-octets source offset 8))
                    (id (latin-1-text header 0 4))
                    (size (if (eq endian :little) (u32le header 4) (u32be header 4)))
                    (content (+ offset 8))
                    (content-end (+ content size))
                    (next (+ content-end (logand size 1))))
               (when (> content-end end)
                 (malformed "Truncated IFF chunk ~S at ~D" id offset))
               (when (> next end)
                 (malformed "Missing even-byte pad on IFF chunk ~S at ~D" id offset))
               (push (make-iff-raw-chunk id offset content content-end next) chunks)
               (setf offset next)))
    (nreverse chunks)))

(defstruct riff-info-record
  chunk key value)

(defun parse-strict-riff-info (source list-chunk)
  "Strictly parse all subchunks of a LIST INFO chunk into RIFF-INFO-RECORDs."
  (loop for sub in (strict-iff-chunks source (+ (iff-raw-chunk-start list-chunk) 4)
                                      (iff-raw-chunk-end list-chunk) :little)
        for key = (cdr (assoc (iff-raw-chunk-id sub) +riff-info-keys+ :test #'string=))
        for value = (when key
                      (decode-riff-info-value
                       (read-octets source (iff-raw-chunk-start sub)
                                    (- (iff-raw-chunk-end sub) (iff-raw-chunk-start sub)))))
        collect (make-riff-info-record :chunk sub :key key :value value)))

(defun riff-info-has-key-p (records key)
  (some (lambda (record) (equal (riff-info-record-key record) key)) records))

(defun riff-info-key-satisfied-p (records key values)
  "Whether RECORDS already store exactly VALUES for KEY with no duplicates or empty copies."
  (let ((matches (remove key records :key #'riff-info-record-key :test-not #'equal)))
    (if (null values)
        (null matches)
        (and (= (length matches) 1)
             (= (length values) 1)
             (equal (riff-info-record-value (first matches)) (first values))))))

(defun edit-riff-info-chunk (source records patch &optional additions)
  "Edit RECORDS according to PATCH (where each entry has either NIL or a single representable value)
and optional ADDITIONS. Returns (values changed-p chunk-bytes-or-nil); NIL bytes means remove the LIST chunk."
  (let ((targets (make-hash-table :test 'equal))
        (changed nil))
    (dolist (entry patch)
      (let ((key (car entry)) (values (cdr entry)))
        (when (or (riff-info-has-key-p records key)
                  (assoc key additions :test #'equal))
          (unless (riff-info-key-satisfied-p records key values)
            (setf changed t))
          (setf (gethash key targets) values))))
    (dolist (entry additions)
      (let ((key (car entry)) (values (cdr entry)))
        (unless (nth-value 1 (gethash key targets))
          (setf changed t
                (gethash key targets) values))))
    (unless changed (return-from edit-riff-info-chunk (values nil nil)))
    (let ((emitted (make-hash-table :test 'equal))
          (parts nil))
      (dolist (record records)
        (let ((key (riff-info-record-key record))
              (sub (riff-info-record-chunk record)))
          (multiple-value-bind (new-values targeted-p)
              (and key (gethash key targets))
            (cond
              ((not targeted-p)
               (push (read-octets source (iff-raw-chunk-header-start sub)
                                  (- (iff-raw-chunk-next sub) (iff-raw-chunk-header-start sub)))
                     parts))
              ((and new-values (not (gethash key emitted)))
               (setf (gethash key emitted) t)
               (push (encode-riff-info-chunk (cdr (assoc key +riff-info-write-keys+ :test #'string=))
                                             (first new-values))
                     parts))))))
      (dolist (entry additions)
        (let ((key (car entry)) (values (cdr entry)))
          (when (and values (not (gethash key emitted)))
            (setf (gethash key emitted) t)
            (push (encode-riff-info-chunk (cdr (assoc key +riff-info-write-keys+ :test #'string=))
                                          (first values))
                  parts))))
      (setf parts (nreverse parts))
      (if (null parts)
          (values t nil)
          (let ((body (concatenate-octets (cons (map 'octets #'char-code "INFO") parts))))
            (values t (iff-chunk-bytes "LIST" body :little)))))))
