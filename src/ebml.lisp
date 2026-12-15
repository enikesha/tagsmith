;;; EBML (Extensible Binary Meta Language, RFC 8794) primitives shared by the Matroska and WebM
;;; reader and writer: VINT element IDs and data sizes, big-endian integers, portable IEEE-754
;;; floats, UTF-8/ASCII strings, CRC-32 elements, and Void padding.
(in-package #:tagsmith)

;;; Well-known EBML and Matroska element IDs (with VINT marker bit included)

(defconstant +ebml-id-ebml+                     #x1A45DFA3)
(defconstant +ebml-id-version+                  #x4286)
(defconstant +ebml-id-read-version+             #x42F7)
(defconstant +ebml-id-max-id-length+            #x42F2)
(defconstant +ebml-id-max-size-length+          #x42F3)
(defconstant +ebml-id-doc-type+                 #x4282)
(defconstant +ebml-id-doc-type-version+         #x4287)
(defconstant +ebml-id-doc-type-read-version+    #x4285)
(defconstant +ebml-id-void+                     #xEC)
(defconstant +ebml-id-crc32+                    #xBF)

;; Segment and top-level Segment children
(defconstant +mkv-id-segment+                   #x18538067)
(defconstant +mkv-id-seek-head+                 #x114D9B74)
(defconstant +mkv-id-seek+                      #x4DBB)
(defconstant +mkv-id-seek-id+                   #x53AB)
(defconstant +mkv-id-seek-position+             #x53AC)
(defconstant +mkv-id-info+                      #x1549A966)
(defconstant +mkv-id-timestamp-scale+           #x2AD7B1)
(defconstant +mkv-id-duration+                  #x4489)
(defconstant +mkv-id-title+                     #x7BA9)
(defconstant +mkv-id-muxing-app+                #x4D80)
(defconstant +mkv-id-writing-app+               #x5741)
(defconstant +mkv-id-tracks+                    #x1654AE6B)
(defconstant +mkv-id-track-entry+               #xAE)
(defconstant +mkv-id-track-number+              #xD7)
(defconstant +mkv-id-track-uid+                 #x73C5)
(defconstant +mkv-id-track-type+                #x83)
(defconstant +mkv-id-codec-id+                  #x86)
(defconstant +mkv-id-codec-private+             #x63A2)
(defconstant +mkv-id-audio+                     #xE1)
(defconstant +mkv-id-sampling-frequency+        #xB5)
(defconstant +mkv-id-output-sampling-frequency+ #x78B5)
(defconstant +mkv-id-channels+                  #x9F)
(defconstant +mkv-id-bit-depth+                 #x6264)
(defconstant +mkv-id-chapters+                  #x1043A770)
(defconstant +mkv-id-edition-entry+             #x45B9)
(defconstant +mkv-id-edition-flag-default+      #x45DB)
(defconstant +mkv-id-chapter-atom+              #xB6)
(defconstant +mkv-id-chapter-time-start+        #x91)
(defconstant +mkv-id-chapter-time-end+          #x92)
(defconstant +mkv-id-chapter-display+           #x80)
(defconstant +mkv-id-chap-string+               #x85)
(defconstant +mkv-id-cluster+                   #x1F43B675)
(defconstant +mkv-id-cluster-timestamp+         #xE7)
(defconstant +mkv-id-cluster-position+          #xA7)
(defconstant +mkv-id-cluster-prev-size+         #xAB)
(defconstant +mkv-id-cues+                      #x1C53BB6B)
(defconstant +mkv-id-cue-point+                 #xBB)
(defconstant +mkv-id-cue-time+                  #xB3)
(defconstant +mkv-id-cue-track-positions+       #xB7)
(defconstant +mkv-id-cue-track+                 #xF7)
(defconstant +mkv-id-cue-cluster-position+      #xF1)
(defconstant +mkv-id-cue-reference+             #xDB)
(defconstant +mkv-id-cue-ref-cluster+           #x97)
(defconstant +mkv-id-attachments+               #x1941A469)
(defconstant +mkv-id-attached-file+             #x61A7)
(defconstant +mkv-id-file-description+          #x467E)
(defconstant +mkv-id-file-name+                 #x466E)
(defconstant +mkv-id-file-media-type+           #x4660)
(defconstant +mkv-id-file-data+                 #x465C)
(defconstant +mkv-id-file-uid+                  #x46AE)
(defconstant +mkv-id-tags+                      #x1254C367)
(defconstant +mkv-id-tag+                       #x7373)
(defconstant +mkv-id-targets+                   #x63C0)
(defconstant +mkv-id-target-type-value+         #x68CA)
(defconstant +mkv-id-target-type+               #x63CA)
(defconstant +mkv-id-tag-track-uid+             #x63C5)
(defconstant +mkv-id-tag-edition-uid+           #x63C9)
(defconstant +mkv-id-tag-chapter-uid+           #x63C4)
(defconstant +mkv-id-tag-attachment-uid+        #x63C6)
(defconstant +mkv-id-simple-tag+                #x67C8)
(defconstant +mkv-id-tag-name+                  #x45A3)
(defconstant +mkv-id-tag-language+              #x447A)
(defconstant +mkv-id-tag-language-bcp47+        #x447B)
(defconstant +mkv-id-tag-default+               #x4484)
(defconstant +mkv-id-tag-string+                #x4487)
(defconstant +mkv-id-tag-binary+                #x4485)

(defparameter +mkv-top-level-ids+
  (list +mkv-id-seek-head+ +mkv-id-info+ +mkv-id-tracks+ +mkv-id-chapters+
        +mkv-id-cluster+ +mkv-id-cues+ +mkv-id-attachments+ +mkv-id-tags+
        +ebml-id-void+ +ebml-id-crc32+)
  "Matroska Segment level-1 element IDs used to bound unknown-size elements.")

;;; VINT decoding from octet vectors

(defun ebml-vint-width (first-octet)
  "Number of octets (1..8) in a VINT starting with FIRST-OCTET, or NIL when FIRST-OCTET is 0."
  (when (plusp first-octet)
    (loop for width from 1 to 8
          for mask = (ash #x80 (- 1 width))
          when (logtest first-octet mask)
            return width)))

(defun ebml-read-id (octets offset end &optional (max-width 4))
  "Read an EBML Element ID at OFFSET within END. Returns (values id next-offset width), or NIL."
  (when (< offset end)
    (let* ((first (aref octets offset))
           (width (ebml-vint-width first)))
      (when (and width (<= width max-width) (<= (+ offset width) end))
        (let* ((mask (ash #x80 (- 1 width)))
               (data-part (logand first (1- mask)))
               (id first))
          (loop for i from 1 below width
                do (let ((b (aref octets (+ offset i))))
                     (setf id (logior (ash id 8) b)
                           data-part (logior (ash data-part 8) b))))
          ;; RFC 8794: all-zero and all-one VINT_DATA are invalid Element IDs,
          ;; except legacy Matroska 0x80 (ChapterDisplay, RFC 9559).
          (when (and (or (plusp data-part) (= id #x80))
                     (< data-part (1- (ash 1 (* 7 width)))))
            (values id (+ offset width) width)))))))

(defun ebml-read-size (octets offset end &optional (max-width 8))
  "Read an EBML Element Data Size at OFFSET within END.
Returns (values size next-offset width unknown-p), or NIL on invalid/truncated input.
When UNKNOWN-P is true, SIZE is NIL."
  (when (< offset end)
    (let* ((first (aref octets offset))
           (width (ebml-vint-width first)))
      (when (and width (<= width max-width) (<= (+ offset width) end))
        (let* ((mask (ash #x80 (- 1 width)))
               (value (logand first (1- mask))))
          (loop for i from 1 below width
                do (setf value (logior (ash value 8) (aref octets (+ offset i)))))
          (let ((unknown-p (= value (1- (ash 1 (* 7 width))))))
            (values (if unknown-p nil value) (+ offset width) width unknown-p)))))))

(defstruct (ebml-element
            (:constructor make-ebml-element (id start data-start end size unknown-p id-width size-width)))
  id start data-start end size unknown-p id-width size-width)

(defun ebml-parse-element-octets (octets offset end &key (max-id-width 4) (max-size-width 8))
  "Parse one EBML element header from OCTETS at OFFSET within END.
Returns an EBML-ELEMENT or NIL when OFFSET >= END; signals MALFORMED-FILE on invalid header."
  (when (< offset end)
    (multiple-value-bind (id after-id id-width)
        (ebml-read-id octets offset end max-id-width)
      (unless id (malformed "Invalid or truncated EBML element ID"))
      (multiple-value-bind (size data-start size-width unknown-p)
          (ebml-read-size octets after-id end max-size-width)
        (unless data-start (malformed "Invalid or truncated EBML element size"))
        (let ((elem-end (if unknown-p end (+ data-start size))))
          (when (> elem-end end)
            (malformed "EBML element extends past its parent"))
          (make-ebml-element id offset data-start elem-end size unknown-p id-width size-width))))))

(defun ebml-read-header-source (source offset limit &key (max-id-width 4) (max-size-width 8))
  "Read one EBML element header directly from SOURCE at OFFSET within LIMIT.
Returns an EBML-ELEMENT or NIL when OFFSET >= LIMIT; signals MALFORMED-FILE on invalid header."
  (when (< offset limit)
    (let* ((avail (min (+ max-id-width max-size-width) (- limit offset)))
           (buf (read-octets source offset avail :partial t)))
      (multiple-value-bind (id after-id id-width)
          (ebml-read-id buf 0 (length buf) max-id-width)
        (unless id (malformed "Invalid or truncated EBML element ID"))
        (multiple-value-bind (size after-size size-width unknown-p)
            (ebml-read-size buf after-id (length buf) max-size-width)
          (unless after-size (malformed "Invalid or truncated EBML element size"))
          (let* ((data-start (+ offset after-size))
                 (elem-end (if unknown-p limit (+ data-start size))))
            (make-ebml-element id offset data-start elem-end size unknown-p id-width size-width)))))))

(defun ebml-child-elements-octets (octets start end &key (max-id-width 4) (max-size-width 8) strict)
  "List all direct child EBML-ELEMENTs inside OCTETS[START..END)."
  (let ((offset start) (children nil))
    (loop while (< offset end)
          do (let ((el (ebml-parse-element-octets octets offset end
                                                  :max-id-width max-id-width
                                                  :max-size-width max-size-width)))
               (when (and strict (ebml-element-unknown-p el))
                 (malformed "Unknown-size child element inside EBML master"))
               (push el children)
               (setf offset (ebml-element-end el))))
    (nreverse children)))

;;; Typed value decoding

(defun ebml-uint (octets start end)
  "Decode an EBML unsigned big-endian integer from OCTETS[START..END) (0..8 bytes)."
  (let ((len (- end start)))
    (when (> len 8)
      (malformed "EBML unsigned integer exceeds 8 octets"))
    (let ((value 0))
      (loop for i from start below end
            do (setf value (logior (ash value 8) (aref octets i))))
      value)))

(defun ebml-float (octets start end)
  "Decode an EBML float (0, 4, or 8 octets) into a double-float, or NIL if NaN/Inf."
  (case (- end start)
    (0 0.0d0)
    (4 (ieee754-float32 (u32be octets start)))
    (8 (ieee754-float64 (u64be octets start)))
    (otherwise (malformed "EBML float must be 0, 4, or 8 octets"))))

(defun ebml-string (octets start end &optional (encoding :utf-8))
  "Decode an EBML string from OCTETS[START..END), stopping at the first NUL padding octet (RFC 8794)."
  (let ((stop (or (position 0 octets :start start :end end) end)))
    (decode-text octets start stop encoding)))

;;; Encoding helpers

(defun ebml-id-width (id)
  "Byte length (1..4) of an EBML Element ID."
  (cond ((<= id #xff) 1)
        ((<= id #xffff) 2)
        ((<= id #xffffff) 3)
        ((<= id #xffffffff) 4)
        (t (error "Invalid EBML element ID: ~X" id))))

(defun ebml-encode-id (id)
  "Encode an EBML Element ID into its minimal 1..4 octet vector."
  (let* ((width (ebml-id-width id))
         (out (make-array width :element-type '(unsigned-byte 8))))
    (dotimes (i width out)
      (setf (aref out i) (ldb (byte 8 (* 8 (- width i 1))) id)))))

(defun ebml-min-size-width (size &optional (max-width 8))
  "Smallest VINT width (1..MAX-WIDTH) that encodes SIZE without colliding with unknown-size."
  (loop for width from 1 to max-width
        when (< size (1- (ash 1 (* 7 width))))
          return width))

(defun ebml-encode-size (size &key (min-width 1) (max-width 8))
  "Encode SIZE as an EBML VINT data size of at least MIN-WIDTH octets (up to MAX-WIDTH)."
  (let ((needed (ebml-min-size-width size max-width)))
    (unless needed
      (unsupported-update "EBML element size exceeds maximum VINT length"))
    (let* ((width (max needed min-width))
           (marker (ash 1 (* 7 width)))
           (encoded (logior marker size))
           (out (make-array width :element-type '(unsigned-byte 8))))
      (when (> width max-width)
        (unsupported-update "EBML element size width exceeds EBMLMaxSizeLength"))
      (dotimes (i width out)
        (setf (aref out i) (ldb (byte 8 (* 8 (- width i 1))) encoded))))))

(defun ebml-encode-uint (value &optional (min-width 1))
  "Encode non-negative integer VALUE as big-endian EBML uint octets (at least MIN-WIDTH bytes)."
  (let* ((bits (integer-length value))
         (needed (max min-width (if (zerop bits) 1 (ceiling bits 8))))
         (out (make-array needed :element-type '(unsigned-byte 8))))
    (when (> needed 8)
      (unsupported-update "EBML unsigned integer exceeds 8 octets"))
    (dotimes (i needed out)
      (setf (aref out i) (ldb (byte 8 (* 8 (- needed i 1))) value)))))

(defun ebml-make-crc32 (body-octets)
  "Build an EBML CRC-32 element (0xBF, 4-byte little-endian IEEE CRC-32) covering BODY-OCTETS."
  (let ((crc (crc32-ieee body-octets))
        (out (make-array 6 :element-type '(unsigned-byte 8))))
    (setf (aref out 0) +ebml-id-crc32+
          (aref out 1) #x84)
    (store-u32le out 2 crc)
    out))

(defun ebml-verify-crc32 (octets start end)
  "If OCTETS[START..END) begins with a CRC-32 element, verify its IEEE CRC-32 matches the rest.
Returns (values had-crc-p valid-p)."
  (when (< start end)
    (let ((first (ebml-parse-element-octets octets start end)))
      (when (= (ebml-element-id first) +ebml-id-crc32+)
        (unless (= (- (ebml-element-end first) (ebml-element-data-start first)) 4)
          (malformed "EBML CRC-32 element must be 4 octets"))
        (let* ((stored (u32le octets (ebml-element-data-start first)))
               (computed (crc32-ieee octets (ebml-element-end first) end)))
          (values t (= stored computed)))))))

(defun ebml-encode-element (id body &key (size-width 1) (max-size-width 8) with-crc-p)
  "Encode an EBML element with ID and BODY (an octet vector or list of octet vectors).
When WITH-CRC-P is true, prepends a valid CRC-32 child element."
  (let* ((raw-body (if (typep body 'octets) body (concatenate-octets body)))
         (final-body (if with-crc-p
                         (concatenate-octets (list (ebml-make-crc32 raw-body) raw-body))
                         raw-body))
         (id-octets (ebml-encode-id id))
         (size-octets (ebml-encode-size (length final-body)
                                        :min-width size-width
                                        :max-width max-size-width)))
    (concatenate-octets (list id-octets size-octets final-body))))

(defun ebml-make-void (total-size &optional (max-size-width 8))
  "Build an EBML Void (0xEC) element of exact length TOTAL-SIZE (must be >= 2)."
  (unless (>= total-size 2)
    (error "EBML Void element requires at least 2 octets, got ~D" total-size))
  (loop for size-width from 1 to max-size-width
        for payload = (- total-size 1 size-width)
        when (and (>= payload 0) (< payload (1- (ash 1 (* 7 size-width)))))
          do (let ((out (make-array total-size :element-type '(unsigned-byte 8) :initial-element 0))
                   (size-octets (ebml-encode-size payload :min-width size-width :max-width max-size-width)))
               (setf (aref out 0) +ebml-id-void+)
               (replace out size-octets :start1 1)
               (return out))
        finally (unsupported-update "Cannot encode EBML Void element of requested size")))

(defun ebml-pad-element-to-slot (id body slot-size &key (max-size-width 8) with-crc-p)
  "Encode element (ID, BODY) to occupy exact length SLOT-SIZE, using trailing Void or widening the
element's VINT size field by 1 byte when the leftover gap is 1 octet. Returns NIL if it does not fit."
  (let* ((raw-body (if (typep body 'octets) body (concatenate-octets body)))
         (final-body (if with-crc-p
                         (concatenate-octets (list (ebml-make-crc32 raw-body) raw-body))
                         raw-body))
         (id-octets (ebml-encode-id id))
         (min-size-w (ebml-min-size-width (length final-body) max-size-width)))
    (when min-size-w
      (let* ((min-total (+ (length id-octets) min-size-w (length final-body)))
             (gap (- slot-size min-total)))
        (cond ((< gap 0) nil)
              ((zerop gap)
               (concatenate-octets
                (list id-octets
                      (ebml-encode-size (length final-body) :min-width min-size-w :max-width max-size-width)
                      final-body)))
              ((= gap 1)
               (when (< min-size-w max-size-width)
                 (concatenate-octets
                  (list id-octets
                        (ebml-encode-size (length final-body) :min-width (1+ min-size-w) :max-width max-size-width)
                        final-body))))
              (t
               (concatenate-octets
                (list id-octets
                      (ebml-encode-size (length final-body) :min-width min-size-w :max-width max-size-width)
                      final-body
                      (ebml-make-void gap max-size-width)))))))))
