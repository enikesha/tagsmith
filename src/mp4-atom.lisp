(in-package #:tagsmith)

(defstruct (mp4-atom (:conc-name atom-) (:constructor make-atom (type start header-size end)))
  "An atom: its four-character TYPE, where it STARTs, how long its header is, and where it ENDs."
  (type "" :type string)
  (start 0 :type index)
  (header-size 8 :type index)
  (end 0 :type index))

(defun atom-content-start (atom) (+ (atom-start atom) (atom-header-size atom)))
(defun atom-content-size (atom) (- (atom-end atom) (atom-content-start atom)))

(defun read-atom (source offset end)
  "The atom whose header is at OFFSET, inside a parent that ends at END; NIL when no atom fits there."
  (when (<= (+ offset 8) end)
    (let* ((header (read-octets source offset 16 :partial t))
           (size (u32be header 0))
           (type (latin-1-text header 4 8)))
      (multiple-value-bind (size header-size)
          (case size
            (0 (values (- end offset) 8))          ; to the end of the parent
            (1 (if (>= (length header) 16) (values (u64be header 8) 16) (values 0 0)))
            (t (values size 8)))
        (when (and (>= size header-size 8) (<= (+ offset size) end))
          (make-atom type offset header-size (+ offset size)))))))

(defun full-box-meta-p (source atom)
  "Whether a meta ATOM is an ISO full box, with a version and flags before its children, as MP4 has it
(QuickTime's has its children right away)."
  (and (string= (atom-type atom) "meta")
       (>= (atom-content-size atom) 4)
       (zerop (u32be (read-octets source (atom-content-start atom) 4) 0))))

(defun child-atoms (source parent &key (skip (if (full-box-meta-p source parent) 4 0)))
  "The atoms inside PARENT, after SKIP octets of its own content (a full box's version and flags)."
  (loop for offset = (+ (atom-content-start parent) skip) then (atom-end child)
        for child = (read-atom source offset (atom-end parent))
        while child
        collect child))

(defun strict-child-atoms (source parent &key (skip (if (full-box-meta-p source parent) 4 0)))
  (let ((offset (+ (atom-content-start parent) skip))
        (atoms nil))
    (when (> offset (atom-end parent))
      (malformed "Truncated ~A atom prefix" (atom-type parent)))
    (loop while (< offset (atom-end parent))
          do (let ((atom (read-atom source offset (atom-end parent))))
               (unless atom (malformed "Invalid atom boundary at ~D" offset))
               (push atom atoms)
               (setf offset (atom-end atom))))
    (nreverse atoms)))

(defun mp4-atom-header (type body-size &optional extended)
  (let* ((extended (or extended (> (+ 8 body-size) #xffffffff)))
         (header (make-array (if extended 16 8) :element-type '(unsigned-byte 8) :initial-element 0))
         (size (+ body-size (length header))))
    (unless (<= size #xffffffffffffffff)
      (unsupported-update "MP4 atom exceeds its 64-bit size limit"))
    (store-u32be header 0 (if extended 1 size))
    (replace header (map 'octets #'char-code type) :start1 4)
    (when extended
      (store-u32be header 8 (ldb (byte 32 32) size))
      (store-u32be header 12 (ldb (byte 32 0) size)))
    header))

(defun mp4-atom-total-size (body-size &optional extended)
  (let* ((extended (or extended (> (+ 8 body-size) #xffffffff)))
         (size (+ body-size (if extended 16 8))))
    (unless (<= size #xffffffffffffffff)
      (unsupported-update "MP4 atom exceeds its 64-bit size limit"))
    size))

(defun mp4-atom-segments (type segments &optional extended)
  (cons (mp4-atom-header type (update-segments-length segments) extended) segments))

(defun mp4-source-atom-length (source atom &optional explicit-size)
  (if (and explicit-size (zerop (u32be (read-octets source (atom-start atom) 4) 0)))
      (mp4-atom-total-size (atom-content-size atom))
      (- (atom-end atom) (atom-start atom))))

(defun mp4-source-atom-segments (source atom &optional explicit-size)
  (if (and explicit-size (zerop (u32be (read-octets source (atom-start atom) 4) 0)))
      (mp4-atom-segments
       (atom-type atom) (list (source-range (atom-content-start atom) (atom-end atom))))
      (list (source-range (atom-start atom) (atom-end atom)))))

(defun mp4-padding-atom-p (atom)
  (member (atom-type atom) '("free" "skip") :test #'equal))

(defun mp4-padding-segments (size)
  (when (plusp size)
    (unless (>= size 8) (malformed "MP4 padding is too short for an atom"))
    (let* ((body-size (- size (if (> size #xffffffff) 16 8)))
           (buffer (make-array (min body-size 65536) :element-type '(unsigned-byte 8)
                                                       :initial-element 0)))
      (cons (mp4-atom-header "free" body-size (> size #xffffffff))
            (loop for remaining = body-size then (- remaining (length buffer))
                  while (plusp remaining)
                  collect (if (>= remaining (length buffer)) buffer (subseq buffer 0 remaining)))))))

(defun mp4-balance-padding (segments target-size)
  "SEGMENTS, which leave out the padding they replace, padded to TARGET-SIZE where an atom can do it.
Otherwise they stay unpadded, for the padding of an enclosing container to make up the difference."
  (let ((needed (- target-size (update-segments-length segments))))
    (if (>= needed 8)
        (append segments (mp4-padding-segments needed))
        segments)))

(defun find-atom (source parent &rest path)
  "The first atom down PATH, a list of types, from PARENT."
  (let ((current parent))
    (dolist (target path current)
      (let* ((skip (if (full-box-meta-p source current) 4 0))
             (found (loop for offset = (+ (atom-content-start current) skip) then (atom-end child)
                          for child = (read-atom source offset (atom-end current))
                          while child
                          when (string= (atom-type child) target)
                            return child)))
        (unless found (return nil))
        (setf current found)))))

